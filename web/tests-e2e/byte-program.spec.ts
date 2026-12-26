import { expect, test, type Page } from '@playwright/test';
import {
  button,
  cell,
  loadMemFile,
  loadSample,
  openMachine,
  register,
  runToHalt,
  step,
} from './helpers';

// "My program" on the machines without an assembler: the bytes of memory.

const newProgram = (page: Page) => button(page, /^NEW$/);
const title = (page: Page) => page.locator('.mem-head .etch');
const problem = (page: Page) => page.locator('.mem-problem');
const box = (page: Page) => page.getByRole('textbox', { name: /^Value at/ });

/** Types bytes in the value box, which must have the focus. */
async function type(page: Page, ...bytes: string[]): Promise<void> {
  await expect(box(page)).toBeFocused();
  for (const byte of bytes) {
    await page.keyboard.type(byte);
    await page.keyboard.press('Enter');
  }
}

async function edit(page: Page, address: number, value: string): Promise<void> {
  await button(page, /^VALUE$/).click();
  await cell(page, address).click();
  await type(page, value);
}

async function copiedLink(page: Page): Promise<string> {
  await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
  await button(page, /^SHARE$/).click();
  await expect(page.locator('.disasm .link-status')).toHaveText('Link copied');
  return page.evaluate(() => navigator.clipboard.readText());
}

for (const machine of ['neander', 'ahmes'] as const) {
  test(`${machine}: a new program is kept, runs from a clean start and can be shared`, async ({
    page,
    browser,
  }) => {
    await openMachine(page, machine);
    await cell(page, 4).click(); // a breakpoint in the sample
    await step(page).click();
    await newProgram(page).click();
    await expect(page.locator('.mcell-bp')).toHaveCount(0);
    await expect(page.locator('.mcell:not(.mcell-zero)')).toHaveCount(0);
    // LDA 08, ADD 08, STA 08, HLT, and the number that it doubles
    await type(page, '20', '08', '30', '08', '10', '08', 'F0', '0', '15');
    await button(page, /^DATA$/).click();
    await cell(page, 8).click();
    await expect(title(page)).toHaveText('MEMORY · MY PROGRAM');
    await runToHalt(page);
    await expect(cell(page, 8)).toHaveText('2A');

    const link = await copiedLink(page); // after the program changed its memory
    expect(link).toMatch(new RegExp(`/${machine}/?#m=`));

    await page.reload();
    await expect(title(page)).toHaveText('MEMORY · MY PROGRAM');
    await expect(cell(page, 8), 'as it was typed').toHaveText('15');
    await expect(cell(page, 8)).toHaveClass(/mcell-data/);

    const other = await browser.newPage();
    await other.goto(link);
    await expect(title(other)).toHaveText('MEMORY · SHARED PROGRAM');
    await expect(cell(other, 8)).toHaveText('15');
    await expect(cell(other, 8)).toHaveClass(/mcell-data/);
    await runToHalt(other);
    await expect(register(other, 'AC')).toHaveText('2A');
    await other.close();
  });
}

test('the first change to a sample makes a copy, without a reset', async ({ page }) => {
  await openMachine(page, 'neander');
  await step(page).click();
  await expect(title(page)).toHaveText('MEMORY · 256 BYTES');
  await edit(page, 0x81, '50');
  await expect(title(page)).toHaveText('MEMORY · MY PROGRAM');
  await expect(register(page, 'PC')).toHaveText('02');
  await expect(cell(page, 0x80)).toHaveClass(/mcell-data/);
  await runToHalt(page);
  await expect(register(page, 'AC')).toHaveText('6A'); // 02 + 50 + 08 + 10

  await loadSample(page, 'neander-sum');
  await expect(cell(page, 0x81)).toHaveText('04');
  await loadSample(page, 'mine');
  await expect(cell(page, 0x81)).toHaveText('50');
  await expect(cell(page, 0x84), 'without the result').toHaveText('00');

  await openMachine(page, 'ahmes'); // each machine has its own
  await expect(title(page)).toHaveText('MEMORY · 256 BYTES');
});

test('moving over cells and marking data do not make a copy', async ({ page }) => {
  await openMachine(page, 'neander');
  await button(page, /^VALUE$/).click();
  await cell(page, 0).click();
  for (let i = 0; i < 3; i++) await page.keyboard.press('Enter');
  await button(page, /^DATA$/).click();
  await cell(page, 0).click();
  await expect(title(page)).toHaveText('MEMORY · 256 BYTES');
  expect(await page.evaluate(() => localStorage.getItem('neander.program'))).toBeNull();
});

test('"My program" is not replaced without asking', async ({ page }) => {
  await openMachine(page, 'neander');
  await newProgram(page).click();
  await type(page, 'F0');
  await loadSample(page, 'neander-sum');

  const questions: string[] = [];
  let answer = false;
  page.on('dialog', async (dialog) => {
    questions.push(dialog.message());
    await (answer ? dialog.accept() : dialog.dismiss());
  });
  await edit(page, 0x81, '50');
  await expect.poll(() => questions).toEqual(['This will replace "My program". Continue?']);
  await expect(cell(page, 0x81)).toHaveText('04');
  await expect(title(page)).toHaveText('MEMORY · 256 BYTES');

  answer = true;
  await edit(page, 0x81, '50');
  await edit(page, 0x82, '51');
  expect(questions, 'asks once').toHaveLength(2);
  await page.reload();
  await expect(cell(page, 0x82)).toHaveText('51');
});

test('a link leaves "My program" alone until the student changes a byte', async ({ page }) => {
  await openMachine(page, 'neander');
  const link = await copiedLink(page); // the sample
  await newProgram(page).click();
  await type(page, 'F0');

  await page.goto(link); // only the fragment changes, so the page does not load again
  await expect(title(page)).toHaveText('MEMORY · SHARED PROGRAM');
  await page.reload();
  await expect(title(page)).toHaveText('MEMORY · SHARED PROGRAM');
  await expect(page.locator('.sd-select option').last()).toHaveText('My program');

  page.once('dialog', (dialog) => dialog.accept());
  await edit(page, 0x81, '50');
  await expect(title(page)).toHaveText('MEMORY · MY PROGRAM');
  expect(page.url()).not.toContain('#');
  await page.reload();
  await expect(cell(page, 0x81)).toHaveText('50');
  await expect(cell(page, 0)).toHaveText('20');
});

test('says that a link is damaged, and keeps working', async ({ page }) => {
  await page.goto('/neander#m=damaged');
  await expect(problem(page)).toHaveText('This link is damaged. Copy it again.');
  await expect(cell(page, 0)).toHaveText('20');
  await edit(page, 0, '30');
  await expect(problem(page)).toHaveCount(0);
});

test('ignores a saved program that it cannot read', async ({ page }) => {
  await page.addInitScript(() => localStorage.setItem('neander.program', '%%%'));
  await openMachine(page, 'neander');
  await expect(cell(page, 0)).toHaveText('20');
  await expect(page.locator('.sd-select')).not.toContainText('My program');
});

test('a program from a .mem file can be changed and shared', async ({ page }) => {
  await openMachine(page, 'neander');
  await loadMemFile(page, 'NDR', { 0: 0x20, 1: 0x10, 2: 0xf0, 0x10: 0x07 });
  await expect(cell(page, 0x10)).toHaveText('07');
  await edit(page, 0x10, '09');
  await button(page, /^100 Hz$/).click();
  const link = await copiedLink(page);
  await button(page, /^1 Hz$/).click();
  await page.goto(link);
  await expect(page.locator('.speed-on')).toHaveText('100 Hz');
  await expect(title(page)).toHaveText('MEMORY · SHARED PROGRAM');
  await runToHalt(page);
  await expect(register(page, 'AC')).toHaveText('09');
});

for (const machine of ['ramses', 'cesar'] as const) {
  test(`${machine}: the source is the program, so changed bytes are not kept`, async ({ page }) => {
    await openMachine(page, machine);
    await edit(page, 0x50, '7F');
    await expect(cell(page, 0x50)).toHaveText('7F');
    await expect(page.locator('.disasm .program-buttons')).toHaveCount(0);
    await page.reload();
    await expect(cell(page, 0x50)).toHaveText('00');
  });
}

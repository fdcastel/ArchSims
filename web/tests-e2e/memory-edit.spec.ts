import { expect, test, type Page } from '@playwright/test';
import {
  breakButton,
  button,
  cell,
  closeDrawer,
  loadSample,
  openDrawer,
  openMachine,
  register,
  run,
  runToHalt,
} from './helpers';

const valueTool = (page: Page) => button(page, /^VALUE$/);
const box = (page: Page) => page.getByRole('textbox', { name: /^Value at/ });
const problem = (page: Page) => page.locator('.mem-problem');

/** Types bytes from an address on, the way a student copies them from paper. */
async function type(page: Page, address: number, bytes: string[]): Promise<void> {
  await cell(page, address).click();
  for (const byte of bytes) {
    await page.keyboard.type(byte);
    await page.keyboard.press('Enter');
  }
}

for (const machine of ['neander', 'ahmes'] as const) {
  test(`${machine}: write a program in machine code and run it`, async ({ page }) => {
    await openMachine(page, machine);
    await valueTool(page).click();
    // LDA 10, ADD 11, STA 12, HLT
    await type(page, 0, ['20', '10', '30', '11', '10', '12', 'f0']);
    await expect(box(page)).toHaveAccessibleName('Value at 07');
    await expect(page.locator('.disasm-row').nth(1)).toContainText('ADD 17');
    await type(page, 0x10, ['2', '28']);
    await expect(cell(page, 0x10)).toHaveText('02');
    await expect(page.locator('.mcell-bp'), 'no breakpoint').toHaveCount(0);
    await expect(page.locator('.ctr', { hasText: 'WRITES' })).toContainText('00000');

    await runToHalt(page);
    await expect(register(page, 'AC')).toHaveText('2A');
    await expect(cell(page, 0x12)).toHaveText('2A');
  });
}

for (const [machine, name, address] of [
  ['ramses', 'BitShift.Ramses', 1],
  ['cesar', 'BitShift.Cesar', 3],
] as const) {
  test(`${machine}: a change lasts until the program is loaded again`, async ({ page }) => {
    await openMachine(page, machine);
    const before = await cell(page, address).innerText();
    const source = await page.locator('.src-list').innerText();
    await valueTool(page).click();
    await type(page, address, ['7F']);
    await expect(cell(page, address)).toHaveText('7F');
    expect(await page.locator('.src-list').innerText(), 'the source stays').toBe(source);
    await expect(page.locator('.src .etch')).toHaveText(`SOURCE · ${name.toUpperCase()}`);
    await loadSample(page);
    await expect(cell(page, address)).toHaveText(before);
  });
}

test('keys: Enter without typing only moves, Esc restores, arrows go around', async ({ page }) => {
  await openMachine(page, 'neander');
  await valueTool(page).click();
  await cell(page, 0x80).click();
  await expect(box(page)).toBeFocused();
  await page.keyboard.press('Enter');
  await expect(box(page)).toHaveAccessibleName('Value at 81');
  await expect(cell(page, 0x80)).toHaveText('02');

  await page.keyboard.type('99');
  await page.keyboard.press('Escape');
  await expect(box(page)).toHaveValue('04');
  await page.keyboard.press('ArrowRight');
  await page.keyboard.press('ArrowDown');
  await expect(box(page)).toHaveAccessibleName('Value at 92');
  await page.keyboard.type('5');
  await page.keyboard.press('ArrowLeft'); // moves the caret, because the text was changed
  await page.keyboard.type('A');
  await page.keyboard.press('ArrowUp'); // writes it
  await expect(cell(page, 0x92)).toHaveText('A5');
  await expect(box(page)).toHaveAccessibleName('Value at 82');
  await expect(cell(page, 0x81)).toHaveText('04');

  await cell(page, 0xff).click();
  await page.keyboard.type('01');
  await page.keyboard.press('Enter');
  await expect(box(page), 'stays on the last cell').toHaveAccessibleName('Value at FF');
  await page.keyboard.press('ArrowDown');
  await expect(box(page)).toHaveAccessibleName('Value at FF');
});

test('works with the keyboard alone', async ({ page }) => {
  await openMachine(page, 'neander');
  await valueTool(page).focus();
  await page.keyboard.press('Enter');
  await cell(page, 0).focus();
  await page.keyboard.press('ArrowRight');
  await page.keyboard.press('Enter');
  await expect(box(page)).toBeFocused();
  await page.keyboard.type('7');
  await page.keyboard.press('Enter');
  await expect(cell(page, 1)).toHaveText('07');
});

test('a click on another cell writes what was typed', async ({ page }) => {
  await openMachine(page, 'neander');
  await valueTool(page).click();
  await cell(page, 0x20).click();
  await page.keyboard.type('AB');
  await cell(page, 0x30).click();
  await expect(cell(page, 0x20)).toHaveText('AB');
  await expect(cell(page, 0x30)).toHaveText('00');
  await expect(box(page)).toHaveAccessibleName('Value at 30');
});

test('refuses what is not a byte, in the base of the grid', async ({ page }) => {
  await openMachine(page, 'neander');
  await valueTool(page).click();
  await cell(page, 0x20).click();
  await page.keyboard.type('G1');
  await page.keyboard.press('Enter');
  await expect(problem(page)).toHaveText('Type a value from 00 to FF.');
  await expect(box(page)).toHaveAccessibleName('Value at 20');
  await cell(page, 0x30).click();
  await expect(box(page), 'stays where the problem is').toHaveAccessibleName('Value at 20');
  await page.keyboard.press('Escape');
  await expect(problem(page)).toHaveCount(0);

  await openDrawer(page);
  await button(page, /^DEC$/).click();
  await closeDrawer(page);
  await type(page, 0x20, ['256']);
  await expect(problem(page)).toHaveText('Type a value from 0 to 255.');
  await box(page).fill('42');
  await expect(problem(page)).toHaveCount(0);
  await button(page, /^ENTER → 21$/).click(); // a number pad has no Enter key
  await expect(cell(page, 0x20)).toHaveText('042');
  await expect(box(page)).toBeFocused();
});

test('writing pauses a running program', async ({ page }) => {
  await openMachine(page, 'neander');
  await valueTool(page).click();
  await type(page, 0, ['80', '00']); // JMP 0
  await run(page).click();
  await expect(breakButton(page)).toBeVisible();
  await type(page, 0x40, ['01']);
  await expect(run(page)).toBeVisible();
  await expect(cell(page, 0x40)).toHaveText('01');
});

test('cesar: edits the page that is shown, also the display', async ({ page }) => {
  await openMachine(page, 'cesar');
  await valueTool(page).click();
  await cell(page, 0x10).click();
  await page.keyboard.type('55'); // not written, and the page changes
  await button(page, /^FFxx$/).click();
  await expect(box(page)).toHaveAccessibleName('Value at FF00');
  await expect(box(page)).toHaveValue('00');
  await type(page, 0xffdc, ['48', '49']);
  await expect(page.locator('.disp')).toContainText(/H\s*I/);
});

test('fits on a phone, without the zoom of iOS', async ({ page }) => {
  await page.setViewportSize({ width: 360, height: 740 });
  for (const machine of ['neander', 'cesar'] as const) {
    await openMachine(page, machine);
    await button(page, /^MEMORY$/).click();
    await valueTool(page).click();
    await cell(page, 3).click();
    await expect(box(page)).toHaveCSS('font-size', '16px');
    expect(await page.evaluate(() => document.documentElement.scrollWidth)).toBeLessThanOrEqual(
      360,
    );
    await expect(button(page, /^ENTER → /)).toBeInViewport({ ratio: 1 });
  }
});

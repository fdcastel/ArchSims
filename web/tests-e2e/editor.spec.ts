import { expect, test, type Page } from '@playwright/test';
import { programToHash } from '../src/stores/link';
import {
  button,
  cell,
  closeDrawer,
  haltLamp,
  loadMemFile,
  loadSample,
  openDrawer,
  openMachine,
  register,
  run,
  runToHalt,
  step,
} from './helpers';

const edit = (page: Page) => button(page, /^EDIT$/);
const newProgram = (page: Page) => button(page, /^NEW$/);
const assemble = (page: Page) => button(page, /^ASSEMBLE$/);
const cancel = (page: Page) => button(page, /^CANCEL$/);
const text = (page: Page) => page.getByRole('textbox', { name: 'Program source' });
const message = (page: Page) => page.locator('.src-problem');
const title = (page: Page) => page.locator('.src .etch');

const programs = {
  ramses: {
    source: '  LDR A #0x2A\n  STR A 100\n  HLT',
    address: 100,
    register: 'RA',
    value: '2A',
  },
  cesar: {
    source: '  MOV #0x2A, R1\n  MOV R1, 100\n  HLT',
    address: 101,
    register: 'R1',
    value: '002A',
  },
};

for (const machine of ['ramses', 'cesar'] as const) {
  const program = programs[machine];

  test(`${machine}: write a program, assemble it and run it`, async ({ page }) => {
    await openMachine(page, machine);
    await cell(page, 2).click(); // a breakpoint in the sample
    await step(page).click();

    await newProgram(page).click();
    await expect(text(page)).toBeFocused();
    await expect(text(page)).toHaveValue('');
    await text(page).fill(program.source);
    await assemble(page).click();

    await expect(text(page)).toHaveCount(0);
    await expect(edit(page)).toBeFocused();
    await expect(title(page)).toHaveText('SOURCE · MY PROGRAM');
    await expect(page.locator('.src-pc')).toContainText('#0x2A');
    await expect(page.locator('.mcell-bp')).toHaveCount(0);
    await expect(page.locator('.ctr', { hasText: 'STEPS' })).toContainText('00000');

    await runToHalt(page);
    await expect(register(page, program.register)).toHaveText(program.value);
    await expect(cell(page, program.address)).toHaveText('2A');
  });

  test(`${machine}: an error marks its line and leaves memory as it was`, async ({ page }) => {
    await openMachine(page, machine);
    const before = await page.locator('.mem-grid').innerText();
    await edit(page).click();
    const sample = await text(page).inputValue();
    expect(sample, 'EDIT starts from the program in memory').toContain('HLT');

    await text(page).fill(`${sample}\n  FOO\n`);
    await assemble(page).click();
    const line = sample.split('\n').length + 1;
    await expect(message(page)).toHaveText(`Line ${line}: unknown instruction: FOO`);
    await expect(page.locator('.ed-error .ed-ln')).toHaveText(String(line));
    await expect(page.locator('.ed-error')).toBeInViewport();
    await expect(text(page)).toBeFocused();
    const caret = await text(page).evaluate((e: HTMLTextAreaElement) => e.selectionStart);
    expect(caret, 'the caret goes to the start of the line').toBe(sample.length + 1);
    expect(await page.locator('.mem-grid').innerText()).toBe(before);

    await page.keyboard.type(';'); // the line becomes a comment
    await expect(message(page)).toHaveCount(0);
    await expect(page.locator('.ed-error')).toHaveCount(0);
    await page.keyboard.press('Control+Enter');
    await expect(text(page)).toHaveCount(0);
  });

  test(`${machine}: the text box covers the line numbers exactly`, async ({ page }) => {
    for (const width of [1440, 375]) {
      await page.setViewportSize({ width, height: 812 });
      await openMachine(page, machine);
      await edit(page).click();
      const lines = Array.from({ length: 60 }, (_, i) => `\tNOP\t; ${'x'.repeat(i * 2)}`);
      await text(page).fill(lines.join('\n'));
      const sizes = await page.evaluate(() => {
        const area = document.querySelector('.ed textarea')!;
        const last = [...document.querySelectorAll('.ed-line')].at(-1)!;
        return {
          scrollsByItself:
            area.scrollHeight > area.clientHeight || area.scrollWidth > area.clientWidth,
          // Height of the text itself: 60 lines, in the box and in the numbers.
          drift: Math.abs(
            area.getBoundingClientRect().bottom - last.getBoundingClientRect().bottom,
          ),
          pageOverflows: document.documentElement.scrollWidth > window.innerWidth + 1,
        };
      });
      expect(sizes, `at ${width}px`).toEqual({
        scrollsByItself: false,
        drift: 0,
        pageOverflows: false,
      });

      // The caret stays in view, also on a line that was not there before.
      const lastLineInView = () =>
        page.evaluate(() => {
          const box = document.querySelector('.ed')!.getBoundingClientRect();
          const last = [...document.querySelectorAll('.ed-line')].at(-1)!.getBoundingClientRect();
          return last.top >= box.top && last.bottom <= box.bottom + 1;
        });
      await page.keyboard.press('Control+End');
      await expect.poll(lastLineInView).toBe(true);
      await page.keyboard.press('Enter');
      await expect(page.locator('.ed-ln').last()).toHaveText('61');
      await expect.poll(lastLineInView, 'after Enter').toBe(true);
    }
  });
}

test('EDIT pauses a running machine', async ({ page }) => {
  await openMachine(page, 'ramses');
  await run(page).click();
  await expect(run(page)).toHaveCount(0);
  await edit(page).click();
  await expect(run(page)).toBeVisible();
});

test('keys: Enter keeps the indentation, Ctrl+Z undoes it, Tab leaves the text', async ({
  page,
}) => {
  await openMachine(page, 'ramses');
  await newProgram(page).click();
  await page.keyboard.type(':Start\n    NOP\nHLT');
  await expect(text(page)).toHaveValue(':Start\n    NOP\n    HLT');
  for (let i = 0; i < 4; i++) await page.keyboard.press('Control+z');
  expect((await text(page).inputValue()).length).toBeLessThan(':Start\n    NOP\n    HLT'.length);
  await page.keyboard.press('Tab');
  await expect(assemble(page)).toBeFocused();
});

test('CANCEL asks before it discards changes', async ({ page }) => {
  await openMachine(page, 'ramses');
  await edit(page).click();
  await cancel(page).click(); // nothing changed, so no question
  await expect(edit(page)).toBeFocused();

  await edit(page).click();
  await text(page).fill('HLT');
  page.once('dialog', (dialog) => dialog.dismiss());
  await cancel(page).click();
  await expect(text(page)).toHaveValue('HLT');
  page.once('dialog', (dialog) => dialog.accept());
  await cancel(page).click();
  await expect(page.locator('.src-list')).toContainText('LDR A #128');
});

test('a program without source text can only be replaced', async ({ page }) => {
  await openMachine(page, 'ramses');
  await edit(page).click();
  await loadMemFile(page, 'RMS', { 0: 0xf0 });
  await expect(page.locator('.src-list')).toHaveText('The program in memory has no source text.');
  await expect(edit(page)).toHaveCount(0);
  await expect(newProgram(page)).toBeVisible();
  await step(page).click();
  await expect(haltLamp(page)).toHaveClass(/lamp-on/);
});

test.describe('My program', () => {
  test('is saved while typing and comes back on the next visit', async ({ page }) => {
    await openMachine(page, 'ramses');
    await newProgram(page).click();
    await page.keyboard.type('LDR A #7');
    await page.reload(); // without ASSEMBLE
    await expect(title(page)).toHaveText('SOURCE · MY PROGRAM');
    await expect(page.locator('.src-row')).toHaveText(/LDR A #7/);
    await expect(cell(page, 1)).toHaveText('07');

    await openMachine(page, 'cesar'); // each machine has its own
    await expect(title(page)).toHaveText('SOURCE · BITSHIFT.CESAR');
  });

  test('opens in the editor when it does not assemble', async ({ page }) => {
    await openMachine(page, 'ramses');
    await newProgram(page).click();
    await page.keyboard.type('NOP\nLDR A :Tex');
    await page.reload();
    await expect(text(page)).toHaveValue('NOP\nLDR A :Tex');
    await expect(message(page)).toHaveText('Line 2: undefined label: Tex');
    await expect(text(page), 'the page does not jump to it').not.toBeFocused();
    await cancel(page).click(); // the sample is in memory, and the text is still saved
    await expect(title(page)).toHaveText('SOURCE · BITSHIFT.RAMSES');
    await page.reload();
    await expect(text(page)).toHaveValue('NOP\nLDR A :Tex');
  });

  test('stays in the list when a sample is loaded', async ({ page }) => {
    await openMachine(page, 'ramses');
    await openDrawer(page);
    await expect(page.locator('.sd-select')).not.toContainText('My program');
    await closeDrawer(page);

    await newProgram(page).click();
    await text(page).fill('HLT');
    await assemble(page).click();
    await expect(page.locator('.sd-select')).toHaveValue('mine');
    await loadSample(page, 'ramses-bitshift');
    await expect(title(page)).toHaveText('SOURCE · BITSHIFT.RAMSES');
    await loadSample(page, 'mine');
    await expect(title(page)).toHaveText('SOURCE · MY PROGRAM');
    await expect(cell(page, 0)).toHaveText('F0');
  });

  test('is not replaced without asking, and CANCEL brings it back', async ({ page }) => {
    await openMachine(page, 'ramses');
    await newProgram(page).click();
    await text(page).fill('HLT');
    await assemble(page).click();
    await edit(page).click(); // it is "My program" itself, so no question
    await cancel(page).click();
    await loadSample(page, 'ramses-bitshift');

    const questions: string[] = [];
    let answer = false;
    page.on('dialog', async (dialog) => {
      questions.push(dialog.message());
      await (answer ? dialog.accept() : dialog.dismiss());
    });
    await edit(page).click();
    await expect.poll(() => questions).toEqual(['This will replace "My program". Continue?']);
    await expect(text(page)).toHaveCount(0);

    answer = true;
    await edit(page).click();
    await text(page).fill('NOP');
    await cancel(page).click();
    await page.reload();
    await expect(title(page)).toHaveText('SOURCE · MY PROGRAM');
    await expect(page.locator('.src-row')).toHaveText(/HLT/);
  });
});

test.describe('links', () => {
  async function copiedLink(page: Page): Promise<string> {
    await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
    await button(page, /^SHARE$/).click();
    await expect(page.locator('.src .link-status')).toHaveText('Link copied');
    return page.evaluate(() => navigator.clipboard.readText());
  }

  for (const machine of ['ramses', 'cesar'] as const) {
    test(`${machine}: a link opens the program for someone else`, async ({ page, browser }) => {
      await openMachine(page, machine);
      await newProgram(page).click();
      await text(page).fill(programs[machine].source);
      await assemble(page).click();
      const link = await copiedLink(page);
      expect(link).toMatch(new RegExp(`/${machine}/?#p=`));

      const other = await browser.newPage();
      await other.goto(link);
      await expect(title(other)).toHaveText('SOURCE · SHARED PROGRAM');
      await expect(run(other), 'nothing runs by itself').toBeVisible();
      await runToHalt(other);
      await expect(cell(other, programs[machine].address)).toHaveText('2A');
      await other.close();
    });
  }

  test('a link opens at the speed that it was shared with', async ({ page, browser }) => {
    const speed = (on: Page) => on.locator('.speed-on');
    await openMachine(page, 'cesar');
    await expect(speed(page)).toHaveText('10 Hz');
    expect(await copiedLink(page), 'the speed of a new page').not.toContain('speed');
    await button(page, /^MAX$/).click();
    const link = await copiedLink(page);
    expect(link).toMatch(/&speed=max$/);

    const other = await browser.newPage();
    await other.goto(link);
    await expect(title(other)).toHaveText('SOURCE · SHARED PROGRAM');
    await expect(speed(other)).toHaveText('MAX');
    await expect(run(other), 'nothing runs by itself').toBeVisible();
    await other.goto(link.replace('max', '100')); // the page does not load again
    await expect(speed(other)).toHaveText('100 Hz');
    await other.goto(link.replace('max', 'warp'));
    await expect(speed(other)).toHaveText('10 Hz');
    await expect(message(other)).toHaveCount(0);
    await other.close();
  });

  test('a link leaves "My program" alone until the student edits', async ({ page }) => {
    await openMachine(page, 'ramses');
    const link = await copiedLink(page); // the sample
    await newProgram(page).click();
    await text(page).fill('HLT');
    await assemble(page).click();

    await page.goto(link); // only the fragment changes, so the page does not load again
    await expect(title(page)).toHaveText('SOURCE · SHARED PROGRAM');
    await page.reload();
    await expect(title(page)).toHaveText('SOURCE · SHARED PROGRAM');
    await expect(page.locator('.sd-select option').last()).toHaveText('My program');

    page.once('dialog', (dialog) => dialog.accept());
    await edit(page).click();
    expect(page.url()).not.toContain('#');
    await text(page).fill('NOP');
    await page.reload();
    await expect(title(page)).toHaveText('SOURCE · MY PROGRAM');
    await expect(page.locator('.src-row')).toHaveText(/NOP/);
  });

  test('says what is wrong with a link that does not work', async ({ page }) => {
    await page.goto('/ramses#p=damaged');
    await expect(message(page)).toHaveText('This link is damaged. Copy it again.');
    await expect(title(page)).toHaveText('SOURCE · BITSHIFT.RAMSES');

    const hash = await programToHash('NOP\nFOO');
    await page.goto(`/ramses${hash}`);
    await expect(message(page)).toHaveText(
      'The program in this link has an error. Line 2: unknown instruction: FOO',
    );
    await loadSample(page);
    await expect(message(page)).toHaveCount(0);
  });

  test('shows the link when the browser does not let the page copy it', async ({ page }) => {
    await page.addInitScript(() => {
      Object.defineProperty(navigator, 'clipboard', { value: undefined }); // as over plain HTTP
    });
    await openMachine(page, 'ramses');
    const shown = page.waitForEvent('dialog').then(async (dialog) => {
      const link = dialog.defaultValue();
      await dialog.dismiss();
      return link;
    });
    await button(page, /^SHARE$/).click();
    expect(await shown).toMatch(/\/ramses\/?#p=/);
  });
});

for (const machine of ['neander', 'ahmes'] as const) {
  test(`${machine} has no assembler, so no editor`, async ({ page }) => {
    await openMachine(page, machine);
    await expect(edit(page)).toHaveCount(0);
    await expect(page.locator('.src')).toHaveCount(0);
  });
}

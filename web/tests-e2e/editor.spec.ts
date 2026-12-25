import { expect, test, type Page } from '@playwright/test';
import {
  button,
  cell,
  haltLamp,
  loadMemFile,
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
const message = (page: Page) => page.locator('.ed-message');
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

for (const machine of ['neander', 'ahmes'] as const) {
  test(`${machine} has no assembler, so no editor`, async ({ page }) => {
    await openMachine(page, machine);
    await expect(edit(page)).toHaveCount(0);
    await expect(page.locator('.src')).toHaveCount(0);
  });
}

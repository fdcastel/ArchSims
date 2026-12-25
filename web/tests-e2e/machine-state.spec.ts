import { expect, test } from '@playwright/test';
import {
  breakButton,
  button,
  cell,
  closeDrawer,
  haltLamp,
  loadMemFile,
  openDrawer,
  openMachine,
  register,
  reset,
  run,
  step,
} from './helpers';

// What the panel shows must match the CPU after every way of changing it.
// The page opens with the machine's first sample loaded; on Neander that is
// "Sum of memory": 0x00 LDA 80, ADD 81, ADD 82, ADD 83, STA 84, 0x0A HLT.

const memoryFile = { 0x00: 0x20, 0x01: 0x10, 0x02: 0xf0, 0x10: 0x55 }; // LDA 10; HLT

test('memory grid shows a value as soon as the program writes it', async ({ page }) => {
  await openMachine(page, 'neander');
  await expect(cell(page, 0x84)).toHaveText('00');
  for (let i = 0; i < 5; i++) await step(page).click();
  await expect(cell(page, 0x84)).toHaveText('1E');
  await expect(cell(page, 0x84)).toHaveClass(/mcell-write/);
});

for (const speed of [/^10 Hz$/, /^100 Hz$/, /^MAX$/]) {
  test(`controls leave the running state on HLT at ${speed.source}`, async ({ page }) => {
    await openMachine(page, 'neander');
    await button(page, speed).click();
    await run(page).click();
    await expect(haltLamp(page)).toHaveClass(/lamp-on/);
    await expect(run(page)).toBeVisible();
    await expect(run(page)).toBeDisabled();
    await expect(breakButton(page)).toHaveCount(0);
  });
}

test('RUN continues from the breakpoint it stopped at', async ({ page }) => {
  await openMachine(page, 'neander');
  await page.locator('.disasm-row', { hasText: 'ADD 130' }).click();
  await button(page, /^MAX$/).click();
  await run(page).click();
  await expect(register(page, 'PC')).toHaveText('04');
  await expect(run(page)).toBeEnabled();
  await run(page).click();
  await expect(haltLamp(page)).toHaveClass(/lamp-on/);
});

test('instruction register shows no address before the first step', async ({ page }) => {
  await openMachine(page, 'neander');
  await expect(page.locator('.ir-addr .segmented')).toHaveText('--');
});

test('instruction register keeps the address of a taken jump', async ({ page }) => {
  await openMachine(page, 'ramses');
  // LDR A #128 (00), SHR A (02), JZ (03), JMP :RepeatRA (05)
  for (let i = 0; i < 4; i++) await step(page).click();
  await expect(register(page, 'PC')).toHaveText('02');
  await expect(page.locator('.ir-addr .segmented')).toHaveText('05');
});

test('LOAD .MEM replaces the sample everywhere', async ({ page }) => {
  await openMachine(page, 'ramses');
  await expect(page.locator('.src')).toHaveCount(1);
  await openDrawer(page);
  await loadMemFile(page, 'RMS', memoryFile); // Ramses 0x20 is LDR A, direct
  await closeDrawer(page);
  await expect(page.locator('.disasm-row').first()).toContainText('LDR A 16');
  await expect(page.locator('.disasm-label')).toHaveCount(0);
  await expect(page.locator('.src .etch')).toHaveText('SOURCE');
  await expect(page.locator('.src-row')).toHaveCount(0);
  await expect(page.locator('.disasm .etch')).toHaveText('DISASSEMBLY');
});

test('RESET restarts the loaded program without touching memory', async ({ page }) => {
  await openMachine(page, 'neander');
  await openDrawer(page);
  await loadMemFile(page, 'NDR', memoryFile);
  await closeDrawer(page);
  await step(page).click();
  await expect(register(page, 'AC')).toHaveText('55');
  await reset(page).click();
  await expect(register(page, 'AC')).toHaveText('00');
  await expect(register(page, 'PC')).toHaveText('00');
  await step(page).click();
  await expect(register(page, 'AC')).toHaveText('55');
});

test('RESET keeps what the program wrote; LOAD brings the sample back', async ({ page }) => {
  await openMachine(page, 'neander');
  await button(page, /^MAX$/).click();
  await run(page).click();
  await expect(haltLamp(page)).toHaveClass(/lamp-on/);
  await reset(page).click();
  await expect(run(page)).toBeEnabled();
  await expect(cell(page, 0x84)).toHaveText('1E');
  await openDrawer(page);
  await button(page, /^\s*↻?\s*LOAD\s*$/).click();
  await closeDrawer(page);
  await expect(cell(page, 0x84)).toHaveText('00');
});

test('service drawer follows the palette', async ({ page }) => {
  await openMachine(page, 'neander');
  const accents = () =>
    page.evaluate(() =>
      ['.chassis', '.service-drawer'].map((s) =>
        getComputedStyle(document.querySelector(s) as Element).getPropertyValue('--accent'),
      ),
    );
  const [chassis, drawer] = await accents();
  expect(drawer).toBe(chassis);
});

test('Cesar keyboard sets the status at 0xFFDA and puts one key in 0xFFDB', async ({ page }) => {
  await openMachine(page, 'cesar');
  await button(page, /^FFxx$/).click();
  const input = page.locator('#kbd-text');
  await input.click();
  await page.keyboard.type('AB');
  await expect(input).toHaveValue('A');
  await page.keyboard.press('Enter');
  await expect(cell(page, 0xffda)).toHaveText('80');
  await expect(cell(page, 0xffda)).toHaveAttribute('title', /addr FFDA/);
  await expect(cell(page, 0xffdb)).toHaveText('41');
});

test('Cesar hides the addressing arrow when its cells are on another page', async ({ page }) => {
  await openMachine(page, 'cesar');
  await openDrawer(page);
  await loadMemFile(page, 'C16', { 0: 0x80, 1: 0x18, 2: 0x00, 3: 0x50, 4: 0xf0 }); // CLR 80(R0)
  await closeDrawer(page);
  await step(page).click();
  await expect(page.locator('.amo')).toHaveClass(/visible/);
  await button(page, /^FFxx$/).click();
  await expect(page.locator('.amo')).not.toHaveClass(/visible/);
});

test('the register that counts a SOB loop tells how many passes are left', async ({ page }) => {
  await openMachine(page, 'cesar');
  // MOV #2, R1; INC R2; SOB R1, 4; HLT
  const program = [0x93, 0xc1, 0x00, 0x02, 0x82, 0x02, 0x51, 0x04, 0xf0];
  await loadMemFile(page, 'C16', program);
  const hint = page.locator('.reg-tile', { hasText: /^R1/ }).locator('.reg-hint');
  await expect(hint).toHaveCount(0);
  const top = () => step(page).evaluate((e) => e.getBoundingClientRect().top + scrollY);
  const before = await top();
  for (const left of [2, 2, 1, 1]) {
    await step(page).click();
    await expect(hint).toHaveText(`loop · ${left} left`);
  }
  expect(await top(), 'the button stays in its place').toBe(before);
  await step(page).click();
  await expect(hint).toHaveCount(0);

  await loadMemFile(page, 'C16', [0x82, 0x02, 0x51, 0x04, 0xf0]); // R1 is 0: a classic mistake
  await expect(hint).toHaveText('loop · 65536 left');
});

test('Cesar shows the offset of a SOB as signed', async ({ page }) => {
  await openMachine(page, 'cesar');
  await loadMemFile(page, 'C16', { 0: 0x51, 1: 0xf6, 12: 0x51, 13: 0x0e }); // SOB R1, -10 goes ahead
  await step(page).click();
  await expect(register(page, 'R7')).toHaveText('000C');
  await expect(page.locator('.ir-group-sub').last()).toHaveText('10');
  await step(page).click();
  await expect(register(page, 'R7')).toHaveText('0000');
  await expect(page.locator('.ir-group-sub').last()).toHaveText('-14');
});

test('Cesar decodes a branch offset as an offset, inside the card', async ({ page }) => {
  await openMachine(page, 'cesar');
  for (let i = 0; i < 3; i++) await step(page).click(); // MOV, ROR R0, BNE :Loop
  await expect(page.locator('.ir-group-sub')).toHaveText(['BNE', 'sub-op', '-4']);
  const card = await page.locator('.ir-decoder').boundingBox();
  const lastBit = await page.locator('.ir-bit').last().boundingBox();
  expect(lastBit!.x + lastBit!.width).toBeLessThan(card!.x + card!.width);
});

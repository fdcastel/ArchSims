import { expect, test, type Page } from '@playwright/test';
import {
  cell,
  closeDrawer,
  haltLamp,
  loadMemFile,
  openDrawer,
  openMachine,
  register,
  run,
  step,
} from './helpers';

// Cesar-specific I/O panels: KeyboardInput (0xFFDA status, 0xFFDB key),
// DisplayPanel (reads from 0xFFDC..), StackPanel (R6 + words).

async function loadHelloSample(page: Page): Promise<void> {
  await openDrawer(page);
  const sel = page.locator('select:visible').first();
  const opts = await sel.locator('option').allInnerTexts();
  const helloIdx = opts.findIndex((o) => /hello/i.test(o));
  expect(helloIdx, 'Hello.Cesar sample present').toBeGreaterThanOrEqual(0);
  await sel.selectOption({ index: helloIdx });
  await page
    .getByRole('button', { name: /^\s*↻?\s*LOAD\s*$/ })
    .first()
    .click();
  await page.waitForTimeout(150);
  await closeDrawer(page);
}

test.describe('Cesar I/O panels', () => {
  test('KEYBOARD panel exposes text + hex inputs both targeting 0xFFDB', async ({ page }) => {
    await page.goto('/cesar');
    const kbd = page.locator('.kbd');
    await expect(kbd, 'keyboard panel rendered').toHaveCount(1);
    // Title strip calls out MEM[FFDB]
    await expect(kbd).toContainText('FFDB');
    // Two visible inputs: text + hex byte
    const inputs = kbd.locator('input:visible');
    await expect(inputs, 'two inputs in keyboard panel').toHaveCount(2);
  });

  test('hex input accepts "7E" and rejects "ZZ" silently', async ({ page }) => {
    await page.goto('/cesar');
    const kbd = page.locator('.kbd');
    const hexInput = kbd.locator('input[placeholder="00..FF"]').first();
    const send = kbd.getByRole('button', { name: /^SEND$/ }).nth(1);
    await hexInput.fill('ZZ');
    await send.click();
    // Invalid hex stays in the field (no submit)
    await expect(hexInput, 'invalid hex stays in input').toHaveValue('ZZ');
    await expect(kbd).not.toContainText('BUSY');

    await hexInput.fill('7E');
    await send.click();
    // Input clears after valid send
    await expect(hexInput, 'hex input cleared after submit').toHaveValue('');
    await expect(kbd).toContainText('BUSY');
  });

  test('a program reads the keys the way the original simulator gives them', async ({ page }) => {
    await openMachine(page, 'cesar');
    await openDrawer(page);
    // 0: MOV 65498, R0 ; AND #128, R0 ; BEQ 0 ; MOV 65499, R1 ; CLR 65498
    // then the same loop again with the key in R2, and HLT
    const waitForKey = (r: number): number[] => [
      ...[0x9b, 0xc0, 0xff, 0xda, 0xd3, 0xc0, 0x00, 0x80, 0x32, 0xf6],
      ...[0x9b, 0xc0 | r, 0xff, 0xdb, 0x80, 0x2f, 0xff, 0xda],
    ];
    await loadMemFile(page, 'C16', { ...[...waitForKey(1), ...waitForKey(2), 0xf0] });
    await closeDrawer(page);

    const kbd = page.locator('.kbd');
    const text = kbd.locator('#kbd-text');
    await text.fill('A');
    await text.press('Enter');
    await expect(text, 'the key was sent').toHaveValue('');
    await expect(kbd).toContainText('BUSY');

    // The original refuses a key while the last one is waiting.
    await text.fill('B');
    await text.press('Enter');
    await expect(text, 'the second key was refused').toHaveValue('B');
    await expect(kbd.getByRole('button', { name: 'SEND' }).first()).toBeDisabled();

    await page.getByRole('button', { name: /^MAX$/ }).click();
    await run(page).click();
    await expect(kbd, 'the program took the first key').not.toContainText('BUSY');
    await expect(register(page, 'R1')).toContainText('0041');
    await expect(haltLamp(page), 'waiting for the second key').not.toHaveClass(/lamp-on/);

    await text.press('Enter');
    await expect(haltLamp(page)).toHaveClass(/lamp-on/);
    await expect(register(page, 'R2')).toContainText('0042');
    await expect(kbd).not.toContainText('BUSY');
  });

  test('DISPLAY panel renders 36 cells starting at 0xFFDC', async ({ page }) => {
    await page.goto('/cesar');
    const disp = page.locator('.disp');
    await expect(disp).toHaveCount(1);
    await expect(disp).toContainText('FFDC');
    await expect(disp.locator('.disp-cell')).toHaveCount(36);
  });

  test('loading Hello.Cesar + RUN writes "HELLO" to the display panel', async ({ page }) => {
    await page.goto('/cesar');
    await loadHelloSample(page);
    await page.getByRole('button', { name: /^MAX$/ }).click();
    await page.getByRole('button', { name: /RUN\s+CONTINUOUS/ }).click();

    // Wait for the chassis HLT lamp to actually light — the flag-bank HLT
    // sublabel text is always present in the DOM, so text-matching on "halt"
    // is not a reliable halt signal.
    const hltLampWrap = page.locator('.chassis-head-right .lamp-wrap').filter({ hasText: 'HLT' });
    await expect(
      hltLampWrap.locator('.lamp.lamp-on'),
      'HLT lamp lights when Hello.Cesar halts',
    ).toHaveCount(1, { timeout: 5000 });

    // Each display cell is its own flex box, so innerText inserts a newline
    // between every char. Strip non-letters to recover the message.
    const dispText = (await page.locator('.disp').innerText()).toUpperCase();
    const letters = dispText.replace(/[^A-Z]/g, '');
    expect(letters, 'display shows HELLO, CESAR! after Hello.Cesar runs').toContain('HELLOCESAR');
  });

  test('STACK panel is hidden until R6 is written', async ({ page }) => {
    // `.stack` is conditionally rendered; hidden while SP === 0 && !r6EverWritten.
    //
    // This previously asserted `count() >= 0` on Cesar, which can never fail,
    // and read both pages without waiting for hydration — so the only thing it
    // could do was flake under parallel load (seen once in a full-suite run).
    // Wait for the island to be interactive, then assert the real property.
    for (const m of ['neander', 'cesar'] as const) {
      await page.goto(`/${m}`, { waitUntil: 'networkidle' });
      // Hydration is done once a register tile has rendered.
      await expect(page.locator('.reg-tile').first()).toBeVisible();
      await expect(
        page.locator('.stack'),
        `${m} hides the stack panel on a fresh load (SP === 0)`,
      ).toHaveCount(0);
    }
  });

  test('STACK panel shows the word a JSR pushes', async ({ page }) => {
    await openMachine(page, 'cesar');
    await openDrawer(page);
    // MOV #0x200, R6 ; MOV #0x1234, R5 ; JSR R5, 32
    const program = [0x93, 0xc6, 0x02, 0x00, 0x93, 0xc5, 0x12, 0x34, 0x65, 0x2f, 0x00, 0x20];
    await loadMemFile(page, 'C16', { ...program });
    await closeDrawer(page);

    for (let i = 0; i < 3; i++) await step(page).click();
    const top = page.locator('.stack .stack-top');
    await expect(page.locator('.stack .stack-sp')).toHaveText('SP=01FE');
    await expect(top).toContainText('01FE');
    await expect(top).toContainText('1234');
  });
});

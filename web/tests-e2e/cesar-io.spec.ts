import { expect, test, type Page } from '@playwright/test';
import { closeDrawer, loadMemFile, openDrawer, openMachine, step } from './helpers';

// Cesar-specific I/O panels: KeyboardInput (writes to 0xFFDA),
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
  test('KEYBOARD panel exposes text + hex inputs both targeting 0xFFDA', async ({ page }) => {
    await page.goto('/cesar');
    const kbd = page.locator('.kbd');
    await expect(kbd, 'keyboard panel rendered').toHaveCount(1);
    // Title strip calls out MEM[FFDA]
    await expect(kbd).toContainText('FFDA');
    // Two visible inputs: text + hex byte
    const inputs = kbd.locator('input:visible');
    await expect(inputs, 'two inputs in keyboard panel').toHaveCount(2);
  });

  test('hex input accepts "7E" and rejects "ZZ" silently', async ({ page }) => {
    await page.goto('/cesar');
    const kbd = page.locator('.kbd');
    const hexInput = kbd.locator('input[placeholder="00..FF"]').first();
    await hexInput.fill('7E');
    await kbd
      .getByRole('button', { name: /^SEND$/ })
      .nth(1)
      .click();
    await page.waitForTimeout(100);
    // Input clears after valid send
    await expect(hexInput, 'hex input cleared after submit').toHaveValue('');

    await hexInput.fill('ZZ');
    await kbd
      .getByRole('button', { name: /^SEND$/ })
      .nth(1)
      .click();
    await page.waitForTimeout(100);
    // Invalid hex stays in the field (no submit)
    await expect(hexInput, 'invalid hex stays in input').toHaveValue('ZZ');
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

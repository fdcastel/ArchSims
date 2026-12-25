import { expect, test, type Page } from '@playwright/test';
import { cell, openMachine } from './helpers';

// Breakpoints without a mouse: each list is one Tab stop, the arrow keys move
// inside it, and Enter or Space sets and clears the breakpoint.

/** Presses Tab until the focus is on an element that matches. */
async function tabTo(page: Page, selector: string): Promise<void> {
  for (let i = 0; i < 60; i++) {
    await page.keyboard.press('Tab');
    if (await page.evaluate((s) => document.activeElement?.matches(s) ?? false, selector)) return;
  }
  throw new Error(`Tab never reached ${selector}`);
}

for (const machine of ['neander', 'ahmes', 'ramses', 'cesar'] as const) {
  test(`${machine}: breakpoints in the disassembly`, async ({ page }) => {
    await openMachine(page, machine);
    const rows = page.locator('.disasm-row');
    await tabTo(page, '.disasm-row');
    await expect(rows.nth(0)).toBeFocused();

    await page.keyboard.press('ArrowDown');
    await expect(rows.nth(1)).toBeFocused();
    const scrolled = await page.evaluate(() => window.scrollY);
    await page.keyboard.press('Space');
    await expect(rows.nth(1)).toHaveAttribute('aria-pressed', 'true');
    await expect(rows.nth(1).locator('.disasm-bp-dot')).toBeVisible();
    expect(await page.evaluate(() => window.scrollY), 'Space does not scroll').toBe(scrolled);

    await page.keyboard.press('Enter');
    await expect(rows.nth(1)).toHaveAttribute('aria-pressed', 'false');

    // One stop: the next Tab leaves the list, and Shift+Tab comes back to the same row.
    await page.keyboard.press('Tab');
    await expect(page.locator('.disasm-row:focus')).toHaveCount(0);
    await page.keyboard.press('Shift+Tab');
    await expect(rows.nth(1)).toBeFocused();
  });

  test(`${machine}: breakpoints in the memory grid`, async ({ page }) => {
    await openMachine(page, machine);
    await tabTo(page, '.mcell');
    await expect(cell(page, 0)).toBeFocused();
    await page.keyboard.press('ArrowLeft'); // already at the first cell
    await expect(cell(page, 0)).toBeFocused();
    await page.keyboard.press('ArrowDown');
    await page.keyboard.press('ArrowRight');
    await expect(cell(page, 0x11)).toBeFocused();
    await page.keyboard.press('Enter');
    await expect(cell(page, 0x11)).toHaveAttribute('aria-pressed', 'true');
    await expect(cell(page, 0x11)).toHaveClass(/mcell-bp/);
    await page.keyboard.press('End');
    await expect(cell(page, 0xff)).toBeFocused();
    await page.keyboard.press('Home');
    await expect(cell(page, 0)).toBeFocused();
  });
}

test('ramses: breakpoints in the source skip the lines without code', async ({ page }) => {
  await openMachine(page, 'ramses');
  const lines = page.locator('.src-row');
  await tabTo(page, '.src-row'); // line 1 is the label :StartRA
  await expect(page.locator('.src-row:focus')).toContainText('LDR A #128');
  await page.keyboard.press('ArrowDown');
  await expect(page.locator('.src-row:focus')).toContainText('SHR A');
  await page.keyboard.press('Enter');
  await expect(lines.nth(3)).toHaveAttribute('aria-pressed', 'true');
  await expect(cell(page, 2)).toHaveClass(/mcell-bp/);
});

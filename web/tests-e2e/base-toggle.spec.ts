import { expect, test } from '@playwright/test';
import { openDrawer, openMachine } from './helpers';

// Regression guard — toggling Memory base HEX → DEC → HEX must
// return the rendered body text to its initial HEX state (with the drawer
// open in both snapshots so the drawer's own DOM is identical).

const machines = ['neander', 'ahmes', 'ramses', 'cesar'] as const;

for (const m of machines) {
  test(`${m} base toggle HEX→DEC→HEX is idempotent`, async ({ page }) => {
    await openMachine(page, m);
    await openDrawer(page);

    const initial = await page.locator('body').innerText();

    await page.getByRole('button', { name: /^DEC$/ }).click();
    const afterDec = await page.locator('body').innerText();
    expect(afterDec, 'DEC changes the body').not.toBe(initial);

    await page.getByRole('button', { name: /^HEX$/ }).click();
    const afterHex = await page.locator('body').innerText();
    expect(afterHex, 'round-trip back to HEX matches initial').toBe(initial);
  });
}

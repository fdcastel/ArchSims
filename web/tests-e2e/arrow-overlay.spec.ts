import { expect, test, type Page } from '@playwright/test';
import { loadMemFile, loadSample, openDrawer, closeDrawer, openMachine, step } from './helpers';

// P8-10 regression guard (BUG-16).
//
// The addressing-mode arrow's label pill was positioned on the Bézier control
// point, which lands in the middle of the memory grid — so the pill covered the
// byte values the arrow exists to explain. The arrow itself may cross cells (it
// is a thin dashed stroke); the opaque label must not.

// Each program's first instruction reads an operand through memory.
const programs = {
  ramses: (page: Page) => loadSample(page),
  cesar: async (page: Page) => {
    await openDrawer(page);
    await loadMemFile(page, 'C16', { 0: 0x80, 1: 0x18, 2: 0x00, 3: 0x50 }); // CLR 80(R0)
    await closeDrawer(page);
  },
};

for (const m of ['ramses', 'cesar'] as const) {
  test(`${m} addressing-mode label does not cover memory cells`, async ({ page }) => {
    await page.setViewportSize({ width: 1440, height: 900 });
    await openMachine(page, m);
    await programs[m](page);
    await step(page).click();
    await expect(page.locator('.amo-label-bg').first()).toBeVisible();

    const clash = await page.evaluate(() => {
      const pill = document.querySelector('.amo-label-bg');
      if (!pill) return [];
      const p = pill.getBoundingClientRect();
      const hits: string[] = [];
      // Byte cells *and* the grid's own labels — the first attempt at this fix
      // cleared the cells but parked the pill on the column-index row instead.
      document.querySelectorAll('[data-addr], .mhead, .mrow-label').forEach((el) => {
        const r = el.getBoundingClientRect();
        const ox = Math.min(p.right, r.right) - Math.max(p.left, r.left);
        const oy = Math.min(p.bottom, r.bottom) - Math.max(p.top, r.top);
        if (ox > 1 && oy > 1) {
          hits.push(
            `${el.getAttribute('data-addr') ?? el.className} covered by ${Math.round(ox * oy)}px²`,
          );
        }
      });
      return hits;
    });

    expect(clash, `label pill overlaps memory cells:\n  ${clash.join('\n  ')}`).toEqual([]);
  });
}

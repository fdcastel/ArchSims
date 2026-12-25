import { expect, test, type Page } from '@playwright/test';

// P8-10 regression guard (BUG-16).
//
// The addressing-mode arrow's label pill was positioned on the Bézier control
// point, which lands in the middle of the memory grid — so the pill covered the
// byte values the arrow exists to explain. The arrow itself may cross cells (it
// is a thin dashed stroke); the opaque label must not.

async function loadDefaultSample(page: Page): Promise<void> {
  await page
    .getByRole('button', { name: /SERVICE PANEL/ })
    .first()
    .click();
  await page.waitForTimeout(150);
  await page.locator('select:visible').first().selectOption({ index: 0 });
  await page
    .getByRole('button', { name: /^\s*↻?\s*LOAD\s*$/ })
    .first()
    .click();
  await page.waitForTimeout(150);
  await page
    .getByRole('button', { name: /Close service panel/i })
    .first()
    .click({ force: true });
  await page.waitForTimeout(150);
}

for (const m of ['ramses', 'cesar'] as const) {
  test(`${m} addressing-mode label does not cover memory cells`, async ({ page }) => {
    await page.setViewportSize({ width: 1440, height: 900 });
    await page.goto(`/${m}`);
    await loadDefaultSample(page);

    // Step until the arrow overlay shows a label (needs an operand instruction).
    const label = page.locator('.amo-label-bg');
    let found = false;
    for (let i = 0; i < 8 && !found; i++) {
      await page.getByRole('button', { name: /STEP/ }).first().click();
      await page.waitForTimeout(120);
      found = (await label.count()) > 0 && (await label.first().isVisible());
    }
    test.skip(!found, `${m} never showed an addressing-mode label in 8 steps`);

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

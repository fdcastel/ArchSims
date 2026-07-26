import { expect, test, type Page } from '@playwright/test';

// P8-05 regression guard (BUG-11).
//
// P7-05 fixed register/memory overlap by putting `overflow: hidden` on
// `.reg-tile`. That stopped the overlap but started silently clipping the
// readouts: Cesar's R0 = 0x1000 rendered as "100", and Neander's AC BIN column
// lost its last digit. A register panel showing a wrong value is worse than one
// that overlaps, and nothing in the suite caught it because the DOM text was
// still correct — only the pixels were missing.
//
// So assert the layout property directly: no register tile may have content
// wider than its own box, at any viewport where the desktop layout applies.

const machines = ['neander', 'ahmes', 'ramses', 'cesar'] as const;

async function overflowingTiles(page: Page) {
  return page.$$eval('.reg-tile', (tiles) =>
    tiles
      .map((el) => ({
        name: (el.querySelector('.reg-name')?.textContent || '?').trim(),
        scrollW: el.scrollWidth,
        clientW: el.clientWidth,
        text: (el.textContent || '').replace(/\s+/g, ' ').trim().slice(0, 40),
      }))
      // 1px of slack for sub-pixel rounding.
      .filter((t) => t.scrollW > t.clientW + 1),
  );
}

for (const vp of [
  { name: 'desktop', width: 1440, height: 900 },
  { name: 'laptop', width: 1280, height: 800 },
]) {
  for (const m of machines) {
    test(`${m} register tiles are not clipped at ${vp.name}`, async ({ page }) => {
      await page.setViewportSize({ width: vp.width, height: vp.height });
      await page.goto(`/${m}`);
      await expect(page.locator('.reg-tile').first()).toBeVisible();

      const bad = await overflowingTiles(page);
      expect(
        bad,
        `clipped register tiles:\n` +
          bad
            .map((t) => `  ${t.name}: content ${t.scrollW}px in ${t.clientW}px box — "${t.text}"`)
            .join('\n'),
      ).toEqual([]);
    });
  }
}

// The value that started it all: Cesar R0 must show all four hex digits after
// the sample sets it to 0x1000.
test('cesar R0 readout shows the full 4-digit word', async ({ page }) => {
  await page.setViewportSize({ width: 1440, height: 900 });
  await page.goto('/cesar');
  const step = page.getByRole('button', { name: /STEP/ }).first();
  await step.click();

  const r0 = page.locator('.reg-tile').first();
  await expect(r0).toContainText('R0');

  const fits = await r0.evaluate((el) => {
    const seg = el.querySelector('.reg-value .segmented') as HTMLElement | null;
    if (!seg) return { chars: 0, segRight: 0, tileRight: 0 };
    return {
      chars: seg.querySelectorAll('.seg-char').length,
      segRight: seg.getBoundingClientRect().right,
      tileRight: el.getBoundingClientRect().right,
    };
  });

  expect(fits.chars, 'R0 renders 4 hex digits').toBe(4);
  expect(fits.segRight, 'all 4 digits sit inside the tile').toBeLessThanOrEqual(
    fits.tileRight,
  );
});

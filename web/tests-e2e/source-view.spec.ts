import { expect, test } from '@playwright/test';

// P8-11 regression guard (BUG-17).
//
// SourceView rendered lines with `white-space: pre` and no overflow handling,
// so a long line was chopped mid-word by the list's clip — "; self-modi" — with
// nothing to indicate text was missing and no way to read the rest.
//
// The property that matters is reachability: a line may be visually truncated,
// but its full text must remain available. Assert that every clipped row
// carries a `title` holding the complete line.

const machines = ['ramses', 'cesar'] as const; // the two panels with a SourceView

for (const m of machines) {
  test(`${m} source lines are never silently truncated`, async ({ page }) => {
    await page.setViewportSize({ width: 1440, height: 900 });
    await page.goto(`/${m}`);
    await expect(page.locator('.src-row').first()).toBeVisible();

    const rows = await page.$$eval('.src-row', (els) =>
      els.map((el) => {
        const text = el.querySelector('.src-text') as HTMLElement | null;
        return {
          clipped: text ? text.scrollWidth > text.clientWidth + 1 : false,
          title: el.getAttribute('title') ?? '',
          shown: (text?.textContent ?? '').trim(),
        };
      }),
    );

    expect(rows.length, `${m} renders source rows`).toBeGreaterThan(0);

    const unreachable = rows.filter((r) => r.clipped && r.title.trim() === '');
    expect(
      unreachable,
      `clipped source rows with no title to recover the text:\n` +
        unreachable.map((r) => `  "${r.shown}"`).join('\n'),
    ).toEqual([]);

    // And the truncation must be an ellipsis, not a hard chop.
    const ellipsis = await page
      .locator('.src-text')
      .first()
      .evaluate((el) => getComputedStyle(el).textOverflow);
    expect(ellipsis, 'source text truncates with an ellipsis').toBe('ellipsis');
  });
}

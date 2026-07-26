import { expect, test, type Page } from '@playwright/test';

// P8-13 regression guard (BUG-18).
//
// The 3-column layout needs a minimum width before the 16-column memory grid
// fits its middle track. Below that it overflowed and painted over the right
// column. Nothing caught it because the suite *samples* widths — 375/768/1440
// in viewport.spec, 1280/1440 in register-fit — and the broken band
// (~1025–1200) fell cleanly between samples.
//
// So sweep the transition range instead of sampling it. The check is
// `scrollWidth > clientWidth`: a parent's bounding rect does NOT grow when a
// child paints outside it, so box-intersection tests are structurally blind to
// this class of defect.

const machines = ['neander', 'ahmes', 'ramses', 'cesar'] as const;

// Every 20px across the transition, plus each panel's breakpoint boundary and
// its immediate neighbours, so an off-by-one in a media query is caught.
function widths(): number[] {
  const w = new Set<number>();
  for (let x = 1000; x <= 1500; x += 20) w.add(x);
  for (const b of [1160, 1200, 1240]) for (const d of [-1, 0, 1]) w.add(b + d);
  return [...w].sort((a, b) => a - b);
}

async function overflowingAt(page: Page, width: number): Promise<string[]> {
  await page.setViewportSize({ width, height: 900 });
  // Let the media query and grid reflow settle.
  await page.waitForTimeout(40);
  return page.evaluate(() => {
    const bad: string[] = [];
    document.querySelectorAll('*').forEach((el) => {
      const e = el as HTMLElement;
      // SVG content (the addressing-mode arrow and its marker) is meant to
      // paint outside its box and has its own overflow semantics — measuring
      // it with HTML box metrics reports false positives.
      if (e instanceof SVGElement || e.closest('svg')) return;
      if (e.clientWidth <= 0 || e.scrollWidth <= e.clientWidth + 1) return;
      const ox = getComputedStyle(e).overflowX;
      // `auto`/`scroll` containers are allowed to overflow — they scroll.
      // `visible`/`clip` means the content escapes or is silently cut.
      if (ox !== 'visible' && ox !== 'clip') return;
      const cls = (e.className || '').toString().split(' ')[0] || e.tagName;
      bad.push(`${cls} (content ${e.scrollWidth} > box ${e.clientWidth})`);
    });
    return [...new Set(bad)];
  });
}

for (const m of machines) {
  test(`${m}: no layout overflow at any width from 1000 to 1500`, async ({ page }) => {
    await page.goto(`/${m}`);
    await expect(page.locator('.reg-tile').first()).toBeVisible();

    const failures: string[] = [];
    for (const w of widths()) {
      const bad = await overflowingAt(page, w);
      if (bad.length) failures.push(`  ${w}px: ${bad.slice(0, 4).join(', ')}`);
    }

    expect(failures, `overflow at these widths:\n${failures.join('\n')}`).toEqual([]);
  });
}

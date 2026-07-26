import { expect, test } from '@playwright/test';

// P6-01 regression guard.
//
// Astro emits no dist/404.html unless a 404 page exists, and a static host then
// falls back to serving index.html with HTTP 200 for any unknown path —
// verified against a local wrangler run before src/pages/404.astro was added.
// A typo'd deep link silently rendering the landing page is a bad miss for a
// site whose whole purpose is deep links to four machine panels.
//
// The host half of the guard is `not_found_handling` in wrangler.jsonc. Note it
// applies to *unmatched* paths only: /404 is a real file and serves with 200, so
// do not assert a 404 status on it.

test('unknown routes return a real 404, not the landing page', async ({ page }) => {
  const res = await page.goto('/no-such-page');

  expect(res?.status(), 'unknown path must not report success').toBe(404);
  await expect(page.locator('.nf-code')).toHaveText('404');
  await expect(page.locator('.nf-title')).toContainText('NO SUCH ADDRESS');

  // And it must not be the index page wearing a 404 status.
  await expect(page.locator('.plaque')).toHaveCount(0);
});

test('404 page links back to the machines', async ({ page }) => {
  await page.goto('/no-such-page');
  await page.getByRole('link', { name: 'NEANDER' }).click();
  await expect(page).toHaveURL(/\/neander\/?$/);
  await expect(page.locator('.reg-tile').first()).toBeVisible();
});

test('every real route resolves without a redirect chain to 404', async ({ page }) => {
  for (const path of ['/', '/neander', '/ahmes', '/ramses', '/cesar', '/manuals/neander']) {
    const res = await page.goto(path);
    expect(res?.status(), `${path} should resolve`).toBeLessThan(400);
  }
});

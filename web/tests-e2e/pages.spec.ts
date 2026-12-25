import { expect, test } from '@playwright/test';
import { machines } from './helpers';

// Addresses, and what search engines and chats read from them. The host in the
// absolute addresses is SITE_URL's default, so only the rest is checked.

for (const path of ['/', ...machines.map((machine) => `/${machine}`)]) {
  test(`${path} has what a share card needs`, async ({ page, request }) => {
    const response = await page.goto(path);
    expect(response!.status()).toBe(200);
    const name = path.slice(1) || 'index';
    const meta = (key: string) =>
      page.locator(`meta[property="${key}"], meta[name="${key}"]`).getAttribute('content');

    expect(await meta('og:title')).toMatch(new RegExp(path.slice(1) || 'ArchSims', 'i'));
    expect(await meta('og:type')).toBe('website');
    expect(await meta('og:site_name')).toBe('ArchSims');
    expect((await meta('og:description'))!.length).toBeGreaterThan(30);
    expect(await meta('twitter:card')).toBe('summary_large_image');

    // Hosts redirect /neander to /neander/, so that is the address of the page.
    const url = new URL((await meta('og:url'))!); // throws when it is relative
    expect(url.pathname).toBe(path === '/' ? '/' : `${path}/`);
    await expect(page.locator('link[rel="canonical"]')).toHaveAttribute('href', url.href);

    const image = new URL((await meta('og:image'))!);
    expect(image.pathname).toBe(`/og/${name}.png`);
    const icon = await page.locator('link[rel="icon"]').getAttribute('href');
    for (const file of [image.pathname, icon!]) {
      const { ok, headers } = await request.get(file).then((r) => ({
        ok: r.ok(),
        headers: r.headers(),
      }));
      expect(ok, file).toBe(true);
      expect(headers['content-type'], file).toContain('image/');
    }
  });

  test(`${path} shows no escape sequence as text`, async ({ page }) => {
    await page.goto(path); // "PC \u2190 00" was on every RESET button once
    expect(await page.locator('body').innerText()).not.toMatch(
      /\\(u[0-9a-f]{4}|x[0-9a-f]{2}|[nrt\\])/i,
    );
  });
}

test('the first page leads to every machine and manual', async ({ page }) => {
  for (const machine of machines) {
    for (const path of [`/${machine}`, `/manuals/${machine}`]) {
      await page.goto('/');
      await page.locator(`.plaque a[href="${path}"], a.plaque[href="${path}"]`).first().click();
      await expect(page).toHaveURL(new RegExp(`${path}/?$`));
      await expect(page.locator('h1')).toContainText(new RegExp(machine, 'i'));
    }
  }
});

// Without a page for it, a host answers a wrong address with the first page and 200.
test('a wrong address is a 404 that leads back to the machines', async ({ page }) => {
  const response = await page.goto('/no-such-page');
  expect(response!.status()).toBe(404);
  await expect(page.locator('.nf-title')).toContainText('NO SUCH ADDRESS');
  await page.getByRole('link', { name: 'NEANDER' }).click();
  await expect(page.locator('h1')).toHaveText('NEANDER');
});

import { expect, test } from '@playwright/test';

// The site serves its own font, so it works offline and no other server learns
// who visits it.
for (const path of ['/', '/neander', '/manuals/neander', '/no-such-page']) {
  test(`${path} loads everything, the font included, from the site itself`, async ({ page }) => {
    const elsewhere: string[] = [];
    page.on('request', (request) => {
      const url = new URL(request.url());
      if (url.protocol.startsWith('http') && url.hostname !== '127.0.0.1') elsewhere.push(url.href);
    });
    await page.goto(path, { waitUntil: 'networkidle' });
    const families = await page.evaluate(async () => {
      await document.fonts.ready;
      return [...document.fonts].filter((f) => f.status === 'loaded').map((f) => f.family);
    });
    expect(elsewhere).toEqual([]);
    expect(families.join()).toContain('IBM Plex Mono');
  });
}

import { expect, test } from '@playwright/test';

// P6-06 — share-card metadata.
//
// Open Graph is invisible until someone pastes a link into Slack or Discord, so
// it rots silently. These assert the properties that actually break cards:
// missing tags, relative image URLs (scrapers ignore them), a canonical that
// disagrees with the page, and images that 404.
//
// Note the absolute URLs here name SITE_URL's default (archsims.example),
// because CI builds without SITE_URL set. The assertions check *absoluteness*
// and the path, never the host — the production host is deploy config.

const pages = [
  { path: '/', slug: 'index', title: /ArchSims/ },
  { path: '/neander', slug: 'neander', title: /NEANDER/ },
  { path: '/ahmes', slug: 'ahmes', title: /AHMES/ },
  { path: '/ramses', slug: 'ramses', title: /RAMSES/ },
  { path: '/cesar', slug: 'cesar', title: /CESAR/ },
] as const;

const content = (name: string, attr: 'property' | 'name' = 'property') => `meta[${attr}="${name}"]`;

for (const p of pages) {
  test(`${p.path} exposes complete share-card metadata`, async ({ page }) => {
    await page.goto(p.path);

    const og = async (n: string, attr: 'property' | 'name' = 'property') =>
      page.locator(content(n, attr)).getAttribute('content');

    expect(await og('og:title'), 'og:title').toMatch(p.title);
    expect(await og('og:type'), 'og:type').toBe('website');
    expect(await og('og:site_name'), 'og:site_name').toBe('ArchSims');
    expect((await og('og:description'))?.length ?? 0, 'og:description non-empty').toBeGreaterThan(
      30,
    );
    expect(await og('twitter:card', 'name'), 'twitter:card').toBe('summary_large_image');

    // Scrapers ignore relative image paths — these must be absolute.
    const image = await og('og:image');
    expect(image, 'og:image is absolute').toMatch(/^https?:\/\//);
    expect(image, "og:image points at this page's card").toContain(`/og/${p.slug}.png`);

    const url = await og('og:url');
    expect(url, 'og:url is absolute').toMatch(/^https?:\/\//);

    // Canonical must agree with og:url, or scrapers and search engines disagree
    // about which URL this page *is*.
    const canonical = await page.locator('link[rel="canonical"]').getAttribute('href');
    expect(canonical, 'canonical matches og:url').toBe(url);
    expect(canonical, 'canonical ends with a trailing slash (hosts redirect bare paths)').toMatch(
      /\/$/,
    );
  });

  test(`${p.path} share image and favicon actually resolve`, async ({ page, request }) => {
    await page.goto(p.path);

    // Fetch by path against the test server — the absolute host in the tag is
    // the production domain, which isn't what's running here.
    const image = await page.locator(content('og:image')).getAttribute('content');
    const imgPath = new URL(image!).pathname;
    const imgRes = await request.get(imgPath);
    expect(imgRes.status(), `${imgPath} resolves`).toBe(200);
    expect(imgRes.headers()['content-type'], `${imgPath} is a PNG`).toContain('image/png');

    const icon = await page.locator('link[rel="icon"]').getAttribute('href');
    const iconRes = await request.get(icon!);
    expect(iconRes.status(), `${icon} resolves`).toBe(200);
  });
}

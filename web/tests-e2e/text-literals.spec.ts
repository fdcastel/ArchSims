import { expect, test } from '@playwright/test';

// P8-04 regression guard (BUG-10).
//
// `sub="PC ← 00"` in Controls.svelte put a JS-style escape inside a plain
// HTML attribute, so every panel's RESET button rendered the literal text
// "PC ← 00". Nothing in the suite noticed, because every other assertion
// matched on substrings that happened to sit either side of it.
//
// Rather than pin the one string, assert the general property: no visible text
// on any page contains an unrendered escape sequence.

const pages = ['/', '/neander', '/ahmes', '/ramses', '/cesar'] as const;

// \uXXXX, \xXX, \n, \t, \\ — as literal two-character sequences in the DOM text.
const ESCAPE_RE = /\\(u[0-9a-fA-F]{4}|x[0-9a-fA-F]{2}|[nrt\\])/;

for (const path of pages) {
  test(`${path} renders no literal escape sequences`, async ({ page }) => {
    await page.goto(path);
    const text = await page.locator('body').innerText();

    const match = text.match(ESCAPE_RE);
    expect(
      match,
      match
        ? `found unrendered escape "${match[0]}" in page text near: ` +
            text.slice(Math.max(0, match.index! - 60), match.index! + 60)
        : '',
    ).toBeNull();
  });
}

test('RESET button sub-label shows a real arrow glyph', async ({ page }) => {
  await page.goto('/neander');
  const reset = page.getByRole('button', { name: /RESET/ }).first();
  await expect(reset).toContainText('PC ← 00');
});

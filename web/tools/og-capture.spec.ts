import { test } from '@playwright/test';
import * as path from 'node:path';
import { fileURLToPath } from 'node:url';

// `"type": "module"` — no __dirname in scope.
const here = path.dirname(fileURLToPath(import.meta.url));

// P6-06 — capture share cards from the *real* chassis.
//
// Deliberately generated rather than hand-drawn: a fork that restyles the panel
// (or changes palette) gets correct cards by re-running `pnpm og`, and the
// images can never drift from what the app actually looks like.
//
// Output lands in public/og/, which the build copies to dist/og/.

const OUT = path.join(here, '..', 'public', 'og');

const targets = [
  { name: 'index', path: '/' },
  { name: 'neander', path: '/neander' },
  { name: 'ahmes', path: '/ahmes' },
  { name: 'ramses', path: '/ramses' },
  { name: 'cesar', path: '/cesar' },
] as const;

for (const t of targets) {
  test(`capture og:image for ${t.name}`, async ({ page }) => {
    await page.goto(t.path, { waitUntil: 'networkidle' });

    // Machine pages are Svelte islands — wait for hydration so the card shows
    // populated registers rather than an empty shell.
    if (t.name !== 'index') {
      await page.locator('.reg-tile').first().waitFor({ state: 'visible' });
      // Step once so the panel looks alive: lit flags, a decoded instruction,
      // a PC caret in the disassembly.
      await page.getByRole('button', { name: /STEP/ }).first().click();
      // Clicking scrolls the button into view, which pushed the chassis header
      // — the machine name, the whole point of the card — off the top of the
      // capture. Return to the top and drop focus so no ring is baked in.
      await page.evaluate(() => {
        (document.activeElement as HTMLElement | null)?.blur();
        window.scrollTo(0, 0);
      });
    }

    // Let fonts settle and the fetch-cycle sweep finish so captures are stable.
    await page.waitForTimeout(700);

    await page.screenshot({
      path: path.join(OUT, `${t.name}.png`),
      // Viewport-sized, not fullPage: the card is the top 756px of the chassis.
      fullPage: false,
      animations: 'disabled',
    });
  });
}

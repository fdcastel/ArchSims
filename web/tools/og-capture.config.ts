import { defineConfig, devices } from '@playwright/test';
import { dirname } from 'node:path';
import { fileURLToPath } from 'node:url';

// The package is `"type": "module"`, so there is no __dirname here.
const here = dirname(fileURLToPath(import.meta.url));

// P6-06 — Open Graph card generation.
//
// Runs as a Playwright project (not a test) purely to reuse `webServer`: it
// builds the site, serves it, captures, and tears down. Invoke via `pnpm og`.
//
// Viewport is 1440x756 rather than the canonical 1200x630. Two reasons:
//   - 1440/756 is the exact same 1.905:1 aspect ratio, so cards render
//     identically — scrapers scale the image, they don't crop it.
//   - At a 1200px CSS viewport, Cesar and Ramses fall below their single-column
//     breakpoints (1240 / 1200, see P8-13), so a 1200-wide capture would show
//     the stacked mobile layout instead of the 3-column panel the card is
//     meant to advertise.
export default defineConfig({
  testDir: here,
  testMatch: /og-capture\.spec\.ts/,
  fullyParallel: false,
  reporter: 'list',
  use: {
    baseURL: 'http://127.0.0.1:4321',
  },
  projects: [
    {
      name: 'chromium',
      // `viewport` MUST come after the device spread — Desktop Chrome carries
      // its own 1280x720, which silently wins otherwise and yields 16:9 cards.
      use: { ...devices['Desktop Chrome'], viewport: { width: 1440, height: 756 } },
    },
  ],
  webServer: {
    command: 'pnpm build && pnpm preview --host 127.0.0.1 --port 4321',
    url: 'http://127.0.0.1:4321',
    reuseExistingServer: !process.env.CI,
    timeout: 180_000,
  },
});

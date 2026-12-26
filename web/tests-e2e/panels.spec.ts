import { expect, test } from '@playwright/test';
import { openMachine, step } from './helpers';

// Compares how the panels look with the pictures in panels.spec.ts-snapshots.
// Fonts render differently on each system, so the pictures come from the image
// that CI uses, and the test runs only there. To accept a new look, see
// "Change how a panel looks" in web/README.md.
test.skip(!process.env.CI, 'the pictures are from the CI image');

// Steps into the first sample of each machine. On Ramses and Cesar the last
// instruction has an operand in memory, so the addressing-mode arrow is drawn.
const machines = [
  { name: 'neander', steps: 5, arrow: false },
  { name: 'ahmes', steps: 5, arrow: false },
  { name: 'ramses', steps: 6, arrow: true },
  { name: 'cesar', steps: 35, arrow: true },
] as const;

// One width on each side of the breakpoint that puts the panel in one column, and a phone.
for (const [width, height] of [
  [1440, 900],
  [1024, 900],
  [412, 743],
] as const) {
  for (const { name, steps, arrow } of machines) {
    test(`${name} looks the same at ${width}px`, async ({ page }) => {
      await page.setViewportSize({ width, height });
      await openMachine(page, name);
      for (let i = 0; i < steps; i++) await step(page).click();
      await expect(page.locator('.amo.visible')).toHaveCount(arrow ? 1 : 0);

      const fontLoaded = await page.evaluate(async () => {
        window.scrollTo(0, 0); // the clicks may have scrolled the page
        await document.fonts.ready;
        return [...document.fonts].some((font) => font.status === 'loaded');
      });
      expect(fontLoaded, 'IBM Plex Mono is loaded').toBe(true);
      // The default threshold (0.2) misses changes between dark colours. Two CI
      // machines can differ in a few pixels of a rounded corner (9 seen).
      const options = { fullPage: true, threshold: 0.02, maxDiffPixels: 40 };
      await expect(page).toHaveScreenshot(`${name}-${width}.png`, options);
    });
  }
}

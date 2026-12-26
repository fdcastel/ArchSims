import AxeBuilder from '@axe-core/playwright';
import { expect, test, type Page } from '@playwright/test';
import { button, openDrawer, openMachine, step } from './helpers';

// The rules of WCAG 2.2 AA that a program can check, such as contrast and the
// size of buttons, on the states a student sees and not only on the first one.

async function check(page: Page, state: string, exclude: string[] = []): Promise<void> {
  const builder = new AxeBuilder({ page });
  for (const selector of exclude) builder.exclude(selector);
  const { violations } = await builder
    // Rows like the ones before them, which take two thirds of the time.
    .exclude('.mrow:nth-child(n+6)')
    .exclude('.disasm-row:nth-child(n+20)')
    .withTags(['wcag2a', 'wcag2aa', 'wcag21a', 'wcag21aa', 'wcag22aa'])
    .analyze();
  const problems = violations.flatMap(({ id, nodes }) =>
    nodes.map(
      (node) => `${id}: ${node.html.slice(0, 90)} | ${node.failureSummary?.split('\n')[1]}`,
    ),
  );
  expect.soft([...new Set(problems)], state).toEqual([]);
}

for (const machine of ['neander', 'ahmes', 'ramses', 'cesar'] as const) {
  for (const palette of ['Amber', 'CRT Green']) {
    test(`${machine} in ${palette} follows WCAG AA`, async ({ page }) => {
      await page.emulateMedia({ reducedMotion: 'reduce' });
      await openMachine(page, machine);
      await openDrawer(page);
      await page.getByRole('button', { name: palette }).click();
      await page.locator('.service-drawer').evaluate((e) => {
        return Promise.all(e.getAnimations().map((animation) => animation.finished));
      });
      await check(page, 'with the drawer open');
      await page.getByRole('button', { name: 'Close', exact: true }).click();
      await expect(page.locator('.sd-backdrop')).toHaveCSS('opacity', '0');

      await check(page, 'before the first step');
      await page.locator('.mcell').nth(4).click(); // a breakpoint
      await button(page, /^DATA$/).click();
      await page.locator('.mcell').nth(40).click();
      for (let i = 0; i < 3; i++) await step(page).click();
      await check(page, 'after a few steps');

      await button(page, /^VALUE$/).click();
      await page.locator('.mcell').nth(20).click();
      await page.keyboard.type('XY');
      await page.keyboard.press('Enter');
      await check(page, 'with a wrong value');

      if (machine === 'ramses' || machine === 'cesar') {
        await button(page, /^EDIT$/).click();
        await check(page, 'in the editor');
        await page.getByRole('textbox', { name: 'Program source' }).fill('NOP\nFOO');
        await button(page, /^ASSEMBLE$/).click();
        await check(page, 'with an error in the editor');
      }
    });
  }
}

// Sixteen cells of the 24px that WCAG asks for are wider than a phone, so the grid
// is left out. Its colours are the same on a wide screen, which is tested above.
for (const machine of ['neander', 'ahmes', 'ramses', 'cesar'] as const) {
  test(`${machine} on a phone follows WCAG AA`, async ({ page }) => {
    await page.emulateMedia({ reducedMotion: 'reduce' });
    await page.setViewportSize({ width: 412, height: 743 });
    await openMachine(page, machine);
    for (let i = 0; i < 3; i++) await step(page).click();
    for (const view of await page.locator('.view-switch button').all()) {
      await view.click();
      await check(page, await view.innerText(), ['.mem-grid']);
    }
    await openDrawer(page);
    await check(page, 'with the drawer open', ['.mem-grid']);
  });
}

test('the first page follows WCAG AA', async ({ page }) => {
  await page.goto('/');
  await check(page, 'first page');
});

test('a manual follows WCAG AA', async ({ page }) => {
  await page.goto('/manuals/cesar');
  await check(page, 'manual');
});

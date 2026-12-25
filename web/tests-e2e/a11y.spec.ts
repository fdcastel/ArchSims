import { expect, test, type Page } from '@playwright/test';

// P7-80 / P6-04 — accessibility smoke.
//
// Written against defects measured on the running UI, not a generic checklist:
//   - the closed Service Drawer left 19 controls in the tab order, so the 14th
//     Tab stop on /neander landed on `sd-close` inside an invisible panel;
//   - machine pages had no headings at all (the chassis title was a <div>);
//   - `:focus-visible` appeared nowhere in the codebase, so keyboard users had
//     no focus indicator on any control.

const machines = ['neander', 'ahmes', 'ramses', 'cesar'] as const;

async function openDrawer(page: Page): Promise<void> {
  await page
    .getByRole('button', { name: /SERVICE PANEL/ })
    .first()
    .click();
  await page.waitForTimeout(250);
}

for (const m of machines) {
  test(`${m}: closed service drawer is not reachable by keyboard`, async ({ page }) => {
    await page.goto(`/${m}`);

    const focusable = await page.$$eval('.service-drawer', (drawers) =>
      drawers.flatMap((d) =>
        [...d.querySelectorAll('button, a[href], input:not([hidden]), select, textarea')]
          .filter((el) => {
            // `inert` on an ancestor removes descendants from the tab order.
            return !el.closest('[inert]') && el.getAttribute('tabindex') !== '-1';
          })
          .map((el) => `${el.tagName.toLowerCase()}.${el.className.toString().split(' ')[0]}`),
      ),
    );

    expect(
      focusable,
      `closed drawer exposes focusable controls:\n  ${focusable.join('\n  ')}`,
    ).toEqual([]);
  });

  test(`${m}: has exactly one h1 naming the machine`, async ({ page }) => {
    await page.goto(`/${m}`);
    const h1 = page.locator('h1');
    await expect(h1).toHaveCount(1);
    await expect(h1).toHaveText(new RegExp(m, 'i'));
  });
}

test('opening the drawer makes its controls reachable again', async ({ page }) => {
  await page.goto('/neander');
  await openDrawer(page);

  const reachable = await page.$$eval(
    '.service-drawer button',
    (els) => els.filter((el) => !el.closest('[inert]')).length,
  );
  expect(reachable, 'open drawer exposes its controls').toBeGreaterThan(0);
});

test('tabbing from the top never lands inside the closed drawer', async ({ page }) => {
  await page.goto('/neander');

  const stops: string[] = [];
  for (let i = 0; i < 16; i++) {
    await page.keyboard.press('Tab');
    stops.push(
      await page.evaluate(() => {
        const a = document.activeElement as HTMLElement | null;
        return a?.closest('.service-drawer') ? 'INSIDE-DRAWER' : 'ok';
      }),
    );
  }
  expect(
    stops.filter((s) => s === 'INSIDE-DRAWER'),
    'no tab stop inside the closed drawer',
  ).toEqual([]);
});

test('interactive controls show a focus ring when focused by keyboard', async ({ page }) => {
  await page.goto('/neander');

  const step = page.getByRole('button', { name: /STEP/ }).first();
  await step.focus();

  const outline = await step.evaluate((el) => {
    const s = getComputedStyle(el);
    return { width: s.outlineWidth, style: s.outlineStyle, offset: s.outlineOffset };
  });

  // Assert *our* ring, not the UA default. Chrome's built-in focus ring
  // computes to `outline-style: auto`; the tokens.css rule is an explicit
  // 2px solid accent outline with a 2px offset. Checking only "some outline
  // exists" passes with the fix reverted, so it would guard nothing.
  expect(outline.style, 'explicit focus ring, not the UA default').toBe('solid');
  expect(outline.width, 'focus ring is 2px').toBe('2px');
  expect(outline.offset, 'focus ring is offset from the control').toBe('2px');
});

import { expect, test, type Page } from '@playwright/test';
import { openMachine } from './helpers';

// Disassembly panel wiring: PC caret tracks the program counter,
// clicking rows invokes the breakpoint toggle, Enter/Space activate rows
// via keyboard, and the ● dot reflects the breakpoint set.

async function loadDefaultSample(page: Page): Promise<void> {
  await page
    .getByRole('button', { name: /SERVICE PANEL/ })
    .first()
    .click();
  await page.waitForTimeout(150);
  await page.locator('select:visible').first().selectOption({ index: 0 });
  await page
    .getByRole('button', { name: /^\s*↻?\s*LOAD\s*$/ })
    .first()
    .click();
  await page.waitForTimeout(150);
  await page
    .getByRole('button', { name: /Close service panel/i })
    .first()
    .click({ force: true });
  await page.waitForTimeout(150);
}

test.describe('Disassembly panel', () => {
  test('Neander renders one row per decoded instruction', async ({ page }) => {
    await page.goto('/neander');
    const rows = page.locator('.disasm-row');
    const n = await rows.count();
    expect(n, 'Neander disassembly has ≥ a handful of rows').toBeGreaterThan(4);
  });

  test('PC caret appears on exactly one row and moves with STEP', async ({ page }) => {
    await page.goto('/neander');
    await loadDefaultSample(page);

    // Exactly one PC row before and after stepping; its address changes.
    const pcRow = page.locator('.disasm-row.disasm-pc');
    await expect(pcRow, 'exactly one PC-marked row at load').toHaveCount(1);
    const pcAddrBefore = await pcRow.locator('.disasm-addr').innerText();

    await page.getByRole('button', { name: /STEP/ }).first().click();
    await page.waitForTimeout(100);

    await expect(pcRow, 'exactly one PC-marked row after STEP').toHaveCount(1);
    const pcAddrAfter = await pcRow.locator('.disasm-addr').innerText();
    expect(pcAddrAfter, 'PC address moves on STEP').not.toBe(pcAddrBefore);
  });

  test('PC row gutter shows ▶ caret glyph', async ({ page }) => {
    await page.goto('/neander');
    const pcRow = page.locator('.disasm-row.disasm-pc');
    await expect(pcRow.locator('.disasm-caret')).toBeVisible();
  });

  test('clicking a row invokes the breakpoint handler without throwing', async ({ page }) => {
    const pageErrors: string[] = [];
    page.on('pageerror', (e) => pageErrors.push(e.message));

    await page.goto('/neander');
    const rows = page.locator('.disasm-row');
    await rows.nth(3).click();
    await page.waitForTimeout(100);
    await rows.nth(3).click();
    await page.waitForTimeout(100);

    expect(pageErrors, 'no page error on repeated toggle').toEqual([]);
  });

  test('rows respond to Enter keyboard activation', async ({ page }) => {
    const pageErrors: string[] = [];
    page.on('pageerror', (e) => pageErrors.push(e.message));

    await page.goto('/neander');
    const rows = page.locator('.disasm-row');
    await rows.nth(2).focus();
    await page.keyboard.press('Enter');
    await page.waitForTimeout(100);
    expect(pageErrors).toEqual([]);
  });

  test('clicking a row toggles the ● breakpoint indicator', async ({ page }) => {
    await page.goto('/neander');
    const rows = page.locator('.disasm-row');
    const dotsBefore = await page.locator('.disasm-bp-dot').count();

    await rows.nth(4).click();
    await page.waitForTimeout(100);
    const dotsAfter = await page.locator('.disasm-bp-dot').count();
    expect(dotsAfter, 'one more bp dot after click').toBe(dotsBefore + 1);

    await rows.nth(4).click();
    await page.waitForTimeout(100);
    const dotsFinal = await page.locator('.disasm-bp-dot').count();
    expect(dotsFinal, 'bp dot removed on second click').toBe(dotsBefore);
  });

  test('disassembly renders rows on all four machines', async ({ page }) => {
    for (const m of ['neander', 'ahmes', 'ramses', 'cesar'] as const) {
      await page.goto('/' + m);
      expect(await page.locator('.disasm-row').count(), `${m} has disasm rows`).toBeGreaterThan(0);
    }
  });

  test('every machine shows a PC marker on initial load', async ({ page }) => {
    for (const m of ['neander', 'ahmes', 'ramses', 'cesar'] as const) {
      await page.goto('/' + m);
      await expect(page.locator('.disasm-row.disasm-pc'), `${m} has PC marker`).toHaveCount(1);
    }
  });

  // Regression guard. Rows carrying a label — ":Start MOV
  // (R7)+, R0" — overflowed the text track and wrapped onto a second line,
  // so row heights varied down the list and the PC caret stopped aligning to
  // a fixed grid. Every row must occupy exactly one line.
  for (const m of ['neander', 'ahmes', 'ramses', 'cesar'] as const) {
    test(`${m} disassembly rows are a uniform height`, async ({ page }) => {
      await page.setViewportSize({ width: 1440, height: 900 });
      await page.goto('/' + m);
      await loadDefaultSample(page);

      const heights = await page.$$eval('.disasm-row', (rows) =>
        rows.map((el) => ({
          h: Math.round(el.getBoundingClientRect().height),
          text: (el.textContent || '').replace(/\s+/g, ' ').trim().slice(0, 44),
        })),
      );
      expect(heights.length, `${m} has disassembly rows`).toBeGreaterThan(0);

      const distinct = [...new Set(heights.map((r) => r.h))];
      expect(
        distinct.length,
        `rows wrapped to differing heights:\n` +
          heights
            .filter((r) => r.h !== heights[0].h)
            .map((r) => `  ${r.h}px — "${r.text}"`)
            .join('\n'),
      ).toBe(1);
    });
  }
});

test('the tooltip of a conditional jump tells when it jumps', async ({ page }) => {
  await openMachine(page, 'ramses');
  const row = (text: string) => page.locator('.disasm-row', { hasText: text });
  await expect(row('JZ 7')).toHaveAttribute('title', 'JZ  7 · jumps if Z = 1');
  await expect(row('JMP 2')).toHaveAttribute('title', 'JMP 2');
});

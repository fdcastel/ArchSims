import { expect, test, type Page } from '@playwright/test';
import {
  cell,
  closeDrawer,
  loadSample,
  openDrawer,
  openMachine,
  reset,
  runToHalt,
} from './helpers';

// P9-08 — Every sample in SAMPLES_BY_MACHINE loads, runs to HALT, and the
// panels surface the end-state. Detailed end-state assertions (specific
// accumulator / register values) live in Vitest core tests; here we assert
// the UI sees the sample, runs it, and reflects the halt.

async function listSamples(page: Page): Promise<Array<{ value: string; label: string }>> {
  await openDrawer(page);
  const opts = await page.locator('select:visible option').evaluateAll((els) =>
    els.map((e) => ({
      value: e.getAttribute('value') ?? '',
      label: (e.textContent ?? '').trim(),
    })),
  );
  await closeDrawer(page);
  return opts;
}

const machines = ['neander', 'ahmes', 'ramses', 'cesar'] as const;

test.describe('Sample registry', () => {
  test('every machine registers at least one sample', async ({ page }) => {
    for (const m of machines) {
      await openMachine(page, m);
      const samples = await listSamples(page);
      expect(samples.length, `${m} has ≥1 sample`).toBeGreaterThan(0);
      for (const s of samples) {
        expect(s.label, `${m} sample has non-empty label`).not.toBe('');
        expect(s.value, `${m} sample has non-empty id`).not.toBe('');
      }
    }
  });

  test('Cesar lists both BitShift and Hello samples', async ({ page }) => {
    await openMachine(page, 'cesar');
    const samples = await listSamples(page);
    const labels = samples.map((s) => s.label.toLowerCase());
    expect(
      labels.some((l) => l.includes('bitshift')),
      'BitShift.Cesar present',
    ).toBe(true);
    expect(
      labels.some((l) => l.includes('hello')),
      'Hello.Cesar present',
    ).toBe(true);
  });

  for (const m of machines) {
    test(`${m}: every registered sample loads and runs to HALT`, async ({ page }) => {
      await openMachine(page, m);
      const samples = await listSamples(page);
      expect(samples.length, `${m} has samples`).toBeGreaterThan(0);

      for (const s of samples) {
        await test.step(s.label, async () => {
          await loadSample(page, s.value);
          await runToHalt(page);
          await reset(page).click();
        });
      }
    });
  }

  test('loading a sample writes the sample bytes into memory (Neander)', async ({ page }) => {
    // Neander sum sample writes 0x02/0x04/0x08/0x10 at 0x80..0x83. Verify by
    // reading the .mem-grid cells at those addresses.
    await openMachine(page, 'neander');
    await loadSample(page, 'neander-sum');
    await expect(cell(page, 0x80)).toHaveText('02');
    await expect(cell(page, 0x81)).toHaveText('04');
    await expect(cell(page, 0x82)).toHaveText('08');
    await expect(cell(page, 0x83)).toHaveText('10');
  });

  test('Neander sum sample ends with AC=0x1E after RUN', async ({ page }) => {
    await openMachine(page, 'neander');
    await loadSample(page, 'neander-sum');
    await runToHalt(page);

    const acTile = page.locator('.reg-tile', { hasText: /^AC/ });
    await expect(acTile, 'AC = 0x1E after sum (02+04+08+10 = 30 = 0x1E)').toContainText('1E');
  });
});

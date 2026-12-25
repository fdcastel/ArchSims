import { expect, test } from '@playwright/test';
import { loadSample, openMachine, runToHalt } from './helpers';

// P7-02 beachhead — one smoke spec per machine. Exercises the core front-panel
// interactions (STEP, RESET, RUN → HALT) so regressions in the Svelte chassis
// are caught before they ship. Real browser, real CPU, no mocks.

const machines = ['neander', 'ahmes', 'ramses', 'cesar'] as const;

for (const m of machines) {
  test.describe(`${m} front panel`, () => {
    test('STEP changes the CPU; RESET restores it', async ({ page }) => {
      await openMachine(page, m);
      // Everything about the CPU; memory is not part of a RESET.
      const cpu = page.locator('.panel-grid > .col').first();
      const before = await cpu.innerText();

      const step = page.getByRole('button', { name: /STEP/ }).first();
      await step.click();
      await step.click();
      await step.click();
      const stepped = await cpu.innerText();
      expect(stepped, 'CPU should change after STEP').not.toBe(before);

      await page.getByRole('button', { name: /RESET/ }).first().click();
      const reset = await cpu.innerText();
      expect(reset, 'RESET should restore initial state').toBe(before);
    });

    test('loading the default sample and running MAX reaches HALT', async ({ page }) => {
      await openMachine(page, m);
      await loadSample(page);
      await runToHalt(page);
    });
  });
}

test('index page shows all four machine cards', async ({ page }) => {
  await page.goto('/');
  for (const m of machines) {
    await expect(page.getByRole('link', { name: new RegExp(m, 'i') }).first()).toBeVisible();
  }
});

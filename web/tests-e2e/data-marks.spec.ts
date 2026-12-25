import { expect, test } from '@playwright/test';
import { button, cell, openMachine } from './helpers';

// Neander cannot tell code from data, so the student marks which bytes are data.

const DATA = /mcell-data/;

test('a click marks a byte as data, and Shift+click up to another one', async ({ page }) => {
  await openMachine(page, 'neander');
  await button(page, /^DATA$/).click();
  await cell(page, 0x10).click();
  await expect(cell(page, 0x10)).toHaveClass(DATA);
  await expect(cell(page, 0x10)).toHaveAttribute('aria-pressed', 'true');
  await cell(page, 0x13).click({ modifiers: ['Shift'] });
  for (const address of [0x11, 0x12, 0x13]) await expect(cell(page, address)).toHaveClass(DATA);
  await expect(cell(page, 0x14)).not.toHaveClass(DATA);
  expect(await page.evaluate(() => getSelection()?.toString()), 'selects no text').toBe('');
  await expect(page.locator('.disasm-row.disasm-data').first()).toHaveText(/10\s*00\s*DATA 0/);
  await expect(page.locator('.mcell-bp'), 'no breakpoint').toHaveCount(0);

  await cell(page, 0x10).click(); // back to code, and the range too
  await cell(page, 0x13).click({ modifiers: ['Shift'] });
  await expect(cell(page, 0x12)).not.toHaveClass(DATA);

  await button(page, /^BREAKPOINT$/).click();
  await cell(page, 0x10).click();
  await expect(cell(page, 0x10)).toHaveClass(/mcell-bp/);
  await expect(cell(page, 0x10)).not.toHaveClass(DATA);
});

test('marks data with the keyboard', async ({ page }) => {
  await openMachine(page, 'ahmes');
  await button(page, /^DATA$/).click();
  await cell(page, 0).focus();
  await page.keyboard.press('Enter');
  await page.keyboard.press('ArrowRight');
  await page.keyboard.press('ArrowRight');
  await page.keyboard.press('Shift+Enter');
  for (const address of [0, 1, 2]) await expect(cell(page, address)).toHaveClass(DATA);
});

test('the data of a sample is marked', async ({ page }) => {
  await openMachine(page, 'neander');
  await expect(page.locator('.mcell-data')).toHaveCount(5);
  await expect(cell(page, 0x80)).toHaveClass(DATA);
});

test('the constants of an assembled program are marked', async ({ page }) => {
  await openMachine(page, 'cesar');
  await button(page, /^NEW$/).click();
  await page
    .getByRole('textbox', { name: 'Program source' })
    .fill('  MOV :Value, R1\n  HLT\n:Value 0x1234\n:Byte 7');
  await button(page, /^ASSEMBLE$/).click();
  await expect(page.locator('.mcell-data')).toHaveText(['12', '34', '07']);
  await expect(cell(page, 5)).toHaveClass(DATA); // MOV takes 4 bytes and HLT 1
});

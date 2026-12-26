import { expect, type Locator, type Page } from '@playwright/test';

export const machines = ['neander', 'ahmes', 'ramses', 'cesar'] as const;
export type MachineName = (typeof machines)[number];

/** Opens a machine page and waits until its buttons respond (Astro drops `ssr` on hydration). */
export async function openMachine(page: Page, machine: MachineName): Promise<void> {
  await page.goto(`/${machine}`);
  await expect(page.locator('astro-island:not([ssr])')).toHaveCount(1);
}

export const button = (page: Page, name: RegExp): Locator =>
  page.getByRole('button', { name }).first();
export const step = (page: Page): Locator => button(page, /^STEP(\s+1 INSTR)?$/);
export const stepBack = (page: Page): Locator => button(page, /^STEP BACK/);
export const run = (page: Page): Locator => button(page, /^RUN(\s+CONTINUOUS)?$/);
export const breakButton = (page: Page): Locator => button(page, /^BREAK\s+PAUSE/);
export const reset = (page: Page): Locator => button(page, /^RESET/);

export const cell = (page: Page, address: number): Locator =>
  page.locator(`.mem-grid [data-addr="${address}"]`);
export const register = (page: Page, name: string): Locator =>
  page.locator('.reg-tile', { hasText: new RegExp(`^${name}`) }).locator('.reg-value');
export const haltLamp = (page: Page): Locator =>
  page.locator('.chassis-head-right .lamp[aria-label="HLT"]');

export async function openDrawer(page: Page): Promise<void> {
  await button(page, /SERVICE/).click(); // in the footer, or in the header on a phone
  await expect(page.locator('aside.service-drawer')).toHaveClass(/sd-open/);
}

export async function closeDrawer(page: Page): Promise<void> {
  await page.keyboard.press('Escape');
  await expect(page.locator('aside.service-drawer')).not.toHaveClass(/sd-open/);
}

/** Loads a bundled sample, the first one unless an id is given, through the drawer. */
export async function loadSample(page: Page, id?: string): Promise<void> {
  await openDrawer(page);
  await page
    .locator('select:visible')
    .first()
    .selectOption(id ?? { index: 0 });
  await button(page, /^\s*↻?\s*LOAD\s*$/).click();
  await closeDrawer(page);
}

export async function runToHalt(page: Page): Promise<void> {
  await expect(haltLamp(page), 'not halted before RUN').not.toHaveClass(/lamp-on/);
  await button(page, /^MAX$/).click();
  await run(page).click();
  await expect(haltLamp(page), 'halted after RUN').toHaveClass(/lamp-on/, { timeout: 8000 });
}

/** Loads a program through the drawer's LOAD .MEM file input. */
export async function loadMemFile(
  page: Page,
  signature: 'NDR' | 'RMS' | 'C16',
  bytes: Record<number, number> | number[],
): Promise<void> {
  const file = Buffer.alloc(4 + (signature === 'C16' ? 65536 : 256));
  file[0] = 0x03;
  file.write(signature, 1, 'latin1');
  for (const [address, value] of Object.entries(bytes)) file[4 + Number(address)] = value;
  await page
    .locator('input[type=file]')
    .setInputFiles({ name: 'test.mem', mimeType: 'application/octet-stream', buffer: file });
}

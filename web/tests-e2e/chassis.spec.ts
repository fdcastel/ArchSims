import { readFile } from 'node:fs/promises';
import { expect, test, type Page } from '@playwright/test';
import {
  breakButton,
  button,
  cell,
  closeDrawer,
  haltLamp,
  loadSample,
  machines,
  openDrawer,
  openMachine,
  register,
  reset,
  run,
  runToHalt,
  step,
} from './helpers';

// What is around the panels, the same on every machine: the lamps, the buttons
// that run the program, the links to the other machines and the service drawer.

const lamp = (page: Page, name: string) =>
  page.locator(`.chassis-head-right .lamp[aria-label="${name}"]`);
const drawer = (page: Page) => page.locator('aside.service-drawer');
const chassis = (page: Page) => page.locator('.chassis');

for (const machine of machines) {
  test(`${machine}: RUN, BREAK, halt and RESET`, async ({ page }) => {
    await openMachine(page, machine);
    // Everything about the CPU. Memory is not part of a RESET.
    const cpu = page.locator('.panel-grid > .col').first();
    const before = await cpu.innerText();
    await expect(lamp(page, 'PWR')).toHaveClass(/lamp-on lamp-red/);
    await expect(lamp(page, 'RUN')).not.toHaveClass(/lamp-on/);
    await expect(breakButton(page)).toHaveCount(0);

    await button(page, /^1 Hz$/).click();
    await run(page).click();
    await expect(lamp(page, 'RUN')).toHaveClass(/lamp-on/);
    await expect(run(page)).toHaveCount(0);
    await expect(step(page)).toBeDisabled();
    await breakButton(page).click();
    await expect(lamp(page, 'RUN')).not.toHaveClass(/lamp-on/);

    await button(page, /^10 Hz$/).click();
    await reset(page).click();
    await runToHalt(page);
    await expect(lamp(page, 'RUN')).not.toHaveClass(/lamp-on/);
    await expect(page.locator('.flag-bank .lamp[aria-label="HLT"]')).toHaveClass(
      /lamp-on lamp-red/,
    );
    await expect(run(page)).toBeDisabled();
    await expect(step(page)).toBeDisabled();

    await button(page, /^10 Hz$/).click();
    await reset(page).click();
    await expect(haltLamp(page)).not.toHaveClass(/lamp-on/);
    await expect(run(page)).toBeEnabled();
    expect(await cpu.innerText()).toBe(before);
  });

  test(`${machine}: every sample in the list runs to its end`, async ({ page }) => {
    await openMachine(page, machine);
    const samples = page.locator('.sd-select option');
    await expect(samples).toHaveText(
      {
        neander: ['Sum of memory', 'Multiply', 'Sum of a list'],
        ahmes: ['SUB + SHR + ROR', '16-bit addition', 'Multiply by shifting'],
        ramses: ['BitShift.Ramses', 'Sum of a list', 'Subroutine'],
        cesar: ['BitShift.Cesar', 'Hello.Cesar', 'Sum of a list', 'Factorial', 'Keyboard'],
      }[machine],
    );
    for (const id of await samples.evaluateAll((all) => all.map((o) => o.getAttribute('value')!))) {
      if (id === 'cesar-keyboard') continue; // it waits for keys, see cesar-io.spec.ts
      await loadSample(page, id);
      await runToHalt(page);
    }
  });

  test(`${machine}: has its name, and links to the other three`, async ({ page }) => {
    await openMachine(page, machine);
    await expect(page.locator('h1')).toHaveText(machine.toUpperCase());
    await expect(page.locator('.serial')).toHaveText(/^SN-\d+ \/ AP-\d+$/);
    const chain = page.locator('.chassis-foot-mid');
    await expect(chain).toHaveText(/NEANDER\s*→\s*AHMES\s*→\s*RAMSES\s*→\s*CESAR/);
    await expect(chain.locator('b')).toHaveText(machine.toUpperCase());
    for (const other of machines.filter((name) => name !== machine)) {
      await page.goto(`/${machine}`);
      await chain.getByRole('link', { name: other.toUpperCase() }).click();
      await expect(page.locator('h1')).toHaveText(other.toUpperCase());
    }
  });
}

test('the drawer opens, and closes in three ways', async ({ page }) => {
  await openMachine(page, 'neander');
  const service = button(page, /SERVICE PANEL/);
  for (const close of [
    () => page.keyboard.press('Escape'),
    () => page.getByRole('button', { name: 'Close', exact: true }).click(),
    () => page.locator('.sd-backdrop').click({ position: { x: 5, y: 5 } }),
  ]) {
    await openDrawer(page);
    await expect(drawer(page)).toHaveAttribute('aria-hidden', 'false');
    await expect(service).toHaveClass(/foot-service-on/);
    await close();
    await expect(drawer(page)).not.toHaveClass(/sd-open/);
    await expect(drawer(page)).toHaveAttribute('aria-hidden', 'true');
    await expect(service).not.toHaveClass(/foot-service-on/);
  }
});

test('Tab never goes into the closed drawer, and shows where it is', async ({ page }) => {
  await openMachine(page, 'neander');
  const inside = () => page.evaluate(() => !!document.activeElement!.closest('.service-drawer'));
  for (let i = 0; i < 30; i++) {
    await page.keyboard.press('Tab');
    expect(await inside(), `stop ${i + 1}`).toBe(false);
  }
  await step(page).focus();
  await expect(step(page)).toHaveCSS('outline-style', 'solid'); // the browser's own is "auto"
  await expect(step(page)).toHaveCSS('outline-width', '2px');
  await expect(step(page)).toHaveCSS('outline-offset', '2px');

  await openDrawer(page);
  await drawer(page).getByRole('button').first().focus();
  expect(await inside()).toBe(true);
});

test('settings change the panel, and each machine keeps its own', async ({ page }) => {
  await openMachine(page, 'neander');
  await openDrawer(page);
  const chosen = drawer(page).locator('.sd-on');
  await expect(chosen).toHaveText(['CRT Green', 'HEX', 'On']);
  await expect(chassis(page)).toHaveClass(/chassis-green ann-on/);
  await expect(cell(page, 1)).toHaveText('80');

  for (const option of ['Amber', 'DEC', 'Off']) {
    await drawer(page).getByRole('button', { name: option, exact: true }).click();
  }
  const changed = async () => {
    await expect(chosen).toHaveText(['Amber', 'DEC', 'Off']);
    await expect(chassis(page)).toHaveClass(/chassis-amber ann-off/);
    await expect(cell(page, 1)).toHaveText('128');
    await expect(page.locator('.note').first()).toBeHidden();
  };
  await changed();
  await page.reload();
  await changed();

  await openMachine(page, 'ahmes');
  await expect(chosen).toHaveText(['CRT Green', 'HEX', 'On']);
  await openMachine(page, 'neander');
  await changed();
  await openDrawer(page);
  await button(page, /^HEX$/).click();
  await expect(cell(page, 1)).toHaveText('80');
});

test('SAVE .MEM writes a file that LOAD .MEM reads', async ({ page }) => {
  await openMachine(page, 'neander');
  await runToHalt(page);
  await openDrawer(page);
  const download = page.waitForEvent('download');
  await button(page, /SAVE \.MEM/).click();
  const file = await download;
  expect(file.suggestedFilename()).toBe('neander-memory.mem');
  const path = await file.path();
  expect((await readFile(path)).subarray(0, 4).toString('latin1')).toBe('\x03NDR');

  await button(page, /FULL RESET/).click();
  await expect(page.locator('.mcell:not(.mcell-zero)')).toHaveCount(0);
  await expect(register(page, 'AC')).toHaveText('00');
  await expect(haltLamp(page)).not.toHaveClass(/lamp-on/);

  await page.locator('input[type=file]').setInputFiles(path);
  await expect(cell(page, 0x84)).toHaveText('1E');
  await closeDrawer(page);
});

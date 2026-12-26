import { expect, test } from '@playwright/test';
import {
  button,
  cell,
  closeDrawer,
  haltLamp,
  loadMemFile,
  loadSample,
  openDrawer,
  openMachine,
  register,
  run,
  runToHalt,
  step,
} from './helpers';

// The devices of Cesar: a keyboard at FFDA and FFDB, a display of 36 characters
// from FFDC on, and the stack.

test('Hello writes on the display', async ({ page }) => {
  await openMachine(page, 'cesar');
  await loadSample(page, 'cesar-hello');
  await runToHalt(page);
  const characters = await page.locator('.disp-cell').allTextContents();
  expect(characters.join('')).toBe('HELLO, CESAR!'.padEnd(36, '·'));
});

test('the display shows printable ASCII, and a dot for any other value', async ({ page }) => {
  await openMachine(page, 'cesar');
  await openDrawer(page);
  const shown: string[] = [];
  for (let from = 0; from < 256; from += 36) {
    const values = Array.from({ length: Math.min(36, 256 - from) }, (_, i) => from + i);
    await loadMemFile(page, 'C16', Object.fromEntries(values.map((v, i) => [0xffdc + i, v])));
    await button(page, /^FFxx$/).dispatchEvent('click'); // it is under the drawer
    const last = values.at(-1)!;
    const lastCell = cell(page, 0xffdc + values.length - 1);
    await expect(lastCell).toHaveText(last.toString(16).toUpperCase().padStart(2, '0'));
    const characters = await page.locator('.disp-ch').allTextContents();
    shown.push(...characters.slice(0, values.length));
  }
  const expected = Array.from({ length: 256 }, (_, v) =>
    v >= 32 && v <= 126 ? String.fromCharCode(v) : '·',
  );
  expect(shown).toEqual(expected);
});

test('the Keyboard sample shows what is typed, up to a full stop', async ({ page }) => {
  await openMachine(page, 'cesar');
  await loadSample(page, 'cesar-keyboard');
  await button(page, /^MAX$/).click();
  await run(page).click();
  for (const key of ['H', 'i', '.']) {
    await page.locator('#kbd-text').fill(key);
    await page.locator('#kbd-text').press('Enter');
    await expect(page.locator('.kbd')).not.toContainText('BUSY');
  }
  await expect(haltLamp(page)).toHaveClass(/lamp-on/);
  const characters = await page.locator('.disp-cell').allTextContents();
  expect(characters.join('')).toBe('Hi'.padEnd(36, '·'));
});

test('the memory grid marks the addresses of the devices', async ({ page }) => {
  await openMachine(page, 'cesar');
  await expect(page.locator('.mcell-mmio')).toHaveCount(0);
  await button(page, /^FFxx$/).click();
  await expect(page.locator('.mcell-mmio')).toHaveCount(38);
  await expect(cell(page, 0xffd9)).not.toHaveClass(/mcell-mmio/);
  await expect(cell(page, 0xffda)).toHaveClass(/mcell-mmio/);
});

test('the keyboard takes a byte in hex, and refuses anything else', async ({ page }) => {
  await openMachine(page, 'cesar');
  const keyboard = page.locator('.kbd');
  const hex = keyboard.locator('input[placeholder="00..FF"]');
  const send = keyboard.getByRole('button', { name: 'SEND' }).nth(1);
  await hex.fill('ZZ');
  await send.click();
  await expect(hex).toHaveValue('ZZ');
  await expect(keyboard).not.toContainText('BUSY');

  await hex.fill('7E');
  await send.click();
  await expect(hex).toHaveValue('');
  await expect(keyboard).toContainText('BUSY');
  await button(page, /^FFxx$/).click();
  await expect(cell(page, 0xffdb)).toHaveText('7E');
});

test('a program reads the keys the way the original simulator gives them', async ({ page }) => {
  await openMachine(page, 'cesar');
  await openDrawer(page);
  // 0: MOV 65498, R0 ; AND #128, R0 ; BEQ 0 ; MOV 65499, R1 ; CLR 65498
  // then the same loop again with the key in R2, and HLT
  const waitForKey = (r: number): number[] => [
    ...[0x9b, 0xc0, 0xff, 0xda, 0xd3, 0xc0, 0x00, 0x80, 0x32, 0xf6],
    ...[0x9b, 0xc0 | r, 0xff, 0xdb, 0x80, 0x2f, 0xff, 0xda],
  ];
  await loadMemFile(page, 'C16', { ...[...waitForKey(1), ...waitForKey(2), 0xf0] });
  await closeDrawer(page);

  const kbd = page.locator('.kbd');
  const text = kbd.locator('#kbd-text');
  await text.fill('A');
  await text.press('Enter');
  await expect(text, 'the key was sent').toHaveValue('');
  await expect(kbd).toContainText('BUSY');

  // The original refuses a key while the last one is waiting.
  await text.fill('B');
  await text.press('Enter');
  await expect(text, 'the second key was refused').toHaveValue('B');
  await expect(kbd.getByRole('button', { name: 'SEND' }).first()).toBeDisabled();

  await page.getByRole('button', { name: /^MAX$/ }).click();
  await run(page).click();
  await expect(kbd, 'the program took the first key').not.toContainText('BUSY');
  await expect(register(page, 'R1')).toContainText('0041');
  await expect(haltLamp(page), 'waiting for the second key').not.toHaveClass(/lamp-on/);

  await text.press('Enter');
  await expect(haltLamp(page)).toHaveClass(/lamp-on/);
  await expect(register(page, 'R2')).toContainText('0042');
  await expect(kbd).not.toContainText('BUSY');
});

test('the stack appears when it is used, with the word that a JSR pushes', async ({ page }) => {
  await openMachine(page, 'cesar');
  await openDrawer(page);
  // MOV #0x200, R6 ; MOV #0x1234, R5 ; JSR R5, 32
  const program = [0x93, 0xc6, 0x02, 0x00, 0x93, 0xc5, 0x12, 0x34, 0x65, 0x2f, 0x00, 0x20];
  await loadMemFile(page, 'C16', { ...program });
  await closeDrawer(page);

  await expect(page.locator('.stack')).toBeHidden(); // until the program uses R6
  for (let i = 0; i < 3; i++) await step(page).click();
  const top = page.locator('.stack .stack-top');
  await expect(page.locator('.stack .stack-sp')).toHaveText('SP=01FE');
  await expect(top).toContainText('01FE');
  await expect(top).toContainText('1234');
});

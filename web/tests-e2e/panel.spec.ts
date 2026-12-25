import { expect, test, type Page } from '@playwright/test';
import { haltLamp, loadSample, machines, openMachine, step, stepBack } from './helpers';

// What every panel shows after some steps of the first sample of each machine.

async function shown(page: Page) {
  return page.evaluate(() => {
    const all = (selector: string) => [...document.querySelectorAll<HTMLElement>(selector)];
    const texts = (selector: string) =>
      all(selector).map((element) => element.innerText.replace(/\s+/g, ' ').trim());
    const lamps = (selector: string) =>
      all(`.flag-bank .lamp${selector}`)
        .map((element) => element.ariaLabel)
        .join(' ');
    const cells = (name: string) =>
      all(`.mcell-${name}`)
        .map((element) => Number(element.dataset.addr).toString(16))
        .join(' ');
    return {
      registers: texts('.reg-tile'),
      active: texts('.reg-active .reg-name').join(' '),
      flags: lamps(''),
      lit: lamps('.lamp-on'),
      changed: lamps('.lamp-changed'),
      ir: [...texts('.ir-addr'), ...texts('.ir-group')],
      operands: texts('.ir-operand-row:not(.ir-operand-filler)'),
      next: texts('.disasm-pc').join(),
      last: texts('.disasm-ir').join(),
      memory: {
        pc: cells('pc'),
        ir: cells('ir'),
        read: cells('read'),
        write: cells('write'),
        address: cells('eff'),
      },
      counters: texts('.ctr'),
    };
  });
}

const expected = {
  neander: {
    steps: 5,
    registers: [
      'AC ACCUMULATOR 1 E DEC 0 3 0 BIN 0 0 0 1 1 1 1 0',
      'PC PROGRAM COUNTER 0 A DEC 0 1 0 BIN 0 0 0 0 1 0 1 0',
    ],
    active: 'AC',
    flags: 'N Z HLT',
    lit: '',
    changed: '',
    ir: ['@ 0 8', 'I I I I 0 0 0 1 STA', '- - - - 0 0 0 0 unused'],
    operands: ['OPCODE 1 0 00010000', 'OPERAND 8 4 → MEM[84]'],
    next: '▶ 0A F0 HLT',
    last: '08 10 84 STA 132',
    memory: { pc: 'a', ir: '8 9', read: '', write: '84', address: '84' },
    counters: ['STEPS 0 0 0 0 5', 'READS 0 0 0 1 4', 'WRITES 0 0 0 0 1'],
  },
  ahmes: {
    steps: 5,
    registers: [
      'AC ACCUMULATOR 0 C DEC 0 1 2 BIN 0 0 0 0 1 1 0 0',
      'PC PROGRAM COUNTER 0 8 DEC 0 0 8 BIN 0 0 0 0 1 0 0 0',
    ],
    active: 'AC',
    flags: 'N Z V C B HLT',
    lit: 'C',
    changed: 'C',
    ir: ['@ 0 7', 'I I I I 1 1 1 0 ROR', '- - - - 0 0 1 0 shift/rot'],
    operands: ['OPCODE E 2 11100010'],
    next: '▶ 08 10 83 :N STA 131',
    last: '07 E2 :S ROR',
    memory: { pc: '8', ir: '7', read: '', write: '', address: '' },
    counters: ['STEPS 0 0 0 0 5', 'READS 0 0 0 1 0', 'WRITES 0 0 0 0 1'],
  },
  ramses: {
    steps: 6,
    registers: [
      'RA 2 0 DEC 0 3 2 BIN 0 0 1 0 0 0 0 0',
      'RB 0 0 DEC 0 0 0 BIN 0 0 0 0 0 0 0 0',
      'RX INDEX 0 0 DEC 0 0 0 BIN 0 0 0 0 0 0 0 0',
      'PC PROGRAM COUNTER 0 5 DEC 0 0 5 BIN 0 0 0 0 0 1 0 1',
    ],
    active: '',
    flags: 'N Z C HLT',
    lit: '',
    changed: '',
    ir: ['@ 0 3', 'I I I I 1 0 1 0 JZ', 'R R 0 0 —', 'M M 0 0 DIRECT'],
    operands: ['OPCODE A 0 10100000', 'OPERAND 0 7 00000111', 'EFF. ADDR 0 7 → MEM[07]'],
    next: '▶ 05 80 02 JMP 2',
    last: '03 A0 07 JZ 7',
    memory: { pc: '5', ir: '3 4', read: '', write: '', address: '7' },
    counters: ['STEPS 0 0 0 0 6', 'READS 0 0 0 1 0', 'WRITES 0 0 0 0 0'],
  },
  cesar: {
    steps: 36,
    registers: [
      'R0 0 0 0 0 DEC 0 0 0 0 0 ± 0',
      'R1 8 0 0 0 DEC 3 2 7 6 8 ± - 3 2 7 6 8',
      'R2 0 0 0 0 DEC 0 0 0 0 0 ± 0',
      'R3 0 0 0 0 DEC 0 0 0 0 0 ± 0',
      'R4 0 0 0 0 DEC 0 0 0 0 0 ± 0',
      'R5 0 0 0 0 DEC 0 0 0 0 0 ± 0',
      'R6 SP 0 0 0 0 DEC 0 0 0 0 0 ± 0',
      'R7 PC 0 0 1 2 DEC 0 0 0 1 8 ± 1 8',
    ],
    active: 'R7',
    flags: 'N Z V C HLT',
    lit: 'N',
    changed: '',
    ir: ['@ 0 0 0 E', 'I I I I 1 0 0 0 INC', 'sub 0 0 1 0 sub-op', 'T T T 1 0 1 1 1 1 ((R)+) R7'],
    operands: ['OPCODE 8 2 10000010', 'BYTE-2 2 F 00101111', 'TGT EFF 0 0 0 8 → MEM[0008]'],
    next: '▶ 0012 30 F0 BR 240',
    last: '000E 82 2F 00 08 INC ((R7)+)',
    memory: { pc: '12', ir: 'e f 10 11', read: '', write: '8', address: '8' },
    counters: ['STEPS 0 0 0 3 6', 'READS 0 0 0 8 2', 'WRITES 0 0 0 0 4'],
  },
};

for (const machine of machines) {
  const { steps, ...panel } = expected[machine];
  test(`${machine} after ${steps} steps`, async ({ page }) => {
    await openMachine(page, machine);
    for (let i = 0; i < steps; i++) await step(page).click();
    expect(await shown(page)).toEqual(panel);
  });
}

for (const machine of machines) {
  test(`${machine} before the first step`, async ({ page }) => {
    await openMachine(page, machine);
    const { registers, lit, changed, memory, counters } = await shown(page);
    expect(registers.map((text) => text.replace(/^.*?(?= 0)/, '')).join('')).not.toMatch(/[1-9]/);
    expect({ lit, changed }).toEqual({ lit: 'Z', changed: '' });
    expect(memory).toEqual({ pc: '0', ir: '', read: '', write: '', address: '' });
    expect(counters).toEqual(['STEPS 0 0 0 0 0', 'READS 0 0 0 0 0', 'WRITES 0 0 0 0 0']);

    await expect(page.locator('.mem-grid .mcell')).toHaveCount(256);
    const digits = [...'0123456789ABCDEF'];
    await expect(page.locator('.mrow-label:not(.mrow-label-corner)')).toHaveText(
      digits.map((digit) => (machine === 'cesar' ? `00${digit}0` : `${digit}0`)),
    );
  });
}

test('Ramses marks the register that the instruction uses', async ({ page }) => {
  await openMachine(page, 'ramses');
  await step(page).click(); // LDR A #128
  await expect(page.locator('.reg-active .reg-name')).toHaveText('RA');
});

test('the tooltip of a conditional jump tells when it jumps', async ({ page }) => {
  await openMachine(page, 'ramses');
  const line = (text: string) => page.locator('.disasm-row', { hasText: text });
  await expect(line('JZ 7')).toHaveAttribute('title', 'JZ  7 · jumps if Z = 1');
  await expect(line('JMP 2')).toHaveAttribute('title', 'JMP 2');
});

test('a click on a line of the program sets a breakpoint, and a second one removes it', async ({
  page,
}) => {
  await openMachine(page, 'neander');
  const line = page.locator('.disasm-row').filter({ hasText: 'HLT' });
  for (const count of [1, 0]) {
    await line.click();
    await expect(page.locator('.disasm-bp')).toHaveCount(count);
    await expect(page.locator('.mcell-bp')).toHaveCount(count);
  }
});

test('the instruction register of Cesar shows both operands of a MOV', async ({ page }) => {
  await openMachine(page, 'cesar');
  await step(page).click(); // MOV #32768, R0
  const { ir, operands } = await shown(page);
  expect(ir).toEqual([
    '@ 0 0 0 0',
    'I I I I 1 0 0 1 MOV',
    'S S S 0 0 1 1 1 1 (R)+ R7',
    'T T T 0 0 0 0 0 0 REG R0',
  ]);
  expect(operands).toEqual([
    'OPCODE 9 3 10010011',
    'BYTE-2 C 0 11000000',
    'SRC EFF 0 0 0 2 → MEM[0002]',
    'TGT R 0 = 8000',
  ]);
});

for (const [machine, sample, lists, steps] of [
  ['neander', 'neander-list', ['.disasm'], 40],
  ['ramses', 'ramses-subroutine', ['.disasm', '.src'], 40],
  ['cesar', 'cesar-factorial', ['.disasm', '.src'], 60],
] as const) {
  test(`${machine}: the lists follow the program, and the page stays`, async ({ page }) => {
    await openMachine(page, machine);
    await loadSample(page, sample);
    await step(page).click();
    const scrolled = await page.evaluate(() => window.scrollY);
    for (let i = 1; i < steps; i++) {
      await step(page).click();
      const outside = await page.evaluate(
        (names) =>
          names.filter((name) => {
            const row = document.querySelector(`${name}-pc`)!.getBoundingClientRect();
            const list = document.querySelector(`${name}-list`)!.getBoundingClientRect();
            return row.top < list.top || row.bottom > list.bottom;
          }),
        lists,
      );
      expect(outside, `after ${i + 1} steps`).toEqual([]);
    }
    expect(await page.evaluate(() => window.scrollY)).toBe(scrolled);
  });
}

for (const machine of machines) {
  test(`${machine}: STEP BACK shows again what was there before each step`, async ({ page }) => {
    await openMachine(page, machine);
    await expect(stepBack(page)).toBeDisabled();
    const before: object[] = [];
    while (before.length < 12 && (await step(page).isEnabled())) {
      before.push(await shown(page));
      await step(page).click();
    }
    expect(before.length).toBeGreaterThan(5);
    while (before.length > 0) {
      await stepBack(page).click();
      expect(await shown(page)).toEqual(before.pop());
    }
    await expect(stepBack(page)).toBeDisabled();
    await expect(haltLamp(page)).not.toHaveClass(/lamp-on/);
  });
}

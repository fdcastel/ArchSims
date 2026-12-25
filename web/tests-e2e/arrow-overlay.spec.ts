import { expect, test, type Page } from '@playwright/test';
import { button, cell, loadMemFile, openMachine, step, type MachineName } from './helpers';

// The arrows between cells of the memory grid. A line may cross the cells, but
// the labels are opaque, so they must not cover anything that a student reads.

const programs: {
  name: string;
  machine: MachineName;
  bytes: number[];
  labels: string[];
}[] = [
  { name: 'LDR A 80,I', machine: 'ramses', bytes: [0x21, 0x50], labels: ['INDIRECT'] },
  { name: 'JSR 80', machine: 'ramses', bytes: [0xc0, 0x50], labels: ['DIRECT', 'RETURN 02'] },
  { name: 'JSR 1', machine: 'ramses', bytes: [0xc0, 0x01], labels: ['DIRECT', 'RETURN 02'] },
  { name: 'CLR 80(R0)', machine: 'cesar', bytes: [0x80, 0x18, 0x00, 0x50], labels: ['N(R)'] },
  {
    name: 'MOV (80(R0)), (96(R0))',
    machine: 'cesar',
    bytes: [0x9e, 0x38, 0x00, 0x50, 0x00, 0x60],
    labels: ['(N(R))', '(N(R))'],
  },
  {
    name: 'MOV 14(R0), 15(R0)', // both labels want the place at the right edge
    machine: 'cesar',
    bytes: [0x96, 0x18, 0x00, 0x0e, 0x00, 0x0f],
    labels: ['N(R)', 'N(R)'],
  },
];

async function covered(page: Page): Promise<string[]> {
  return page.evaluate(() => {
    const labels = [...document.querySelectorAll('.amo-label-bg')];
    const others = document.querySelectorAll('[data-addr], .mhead, .mrow-label, .lg, .mem-head *');
    const wrap = document.querySelector('.mem-wrap')!.getBoundingClientRect();
    const problems: string[] = [];
    for (const [i, label] of labels.entries()) {
      const a = label.getBoundingClientRect();
      if (a.left < wrap.left || a.right > wrap.right) problems.push(`label ${i} leaves the card`);
      for (const other of [...others, ...labels.slice(i + 1)]) {
        const b = other.getBoundingClientRect();
        const x = Math.min(a.right, b.right) - Math.max(a.left, b.left);
        const y = Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top);
        if (x > 1 && y > 1) problems.push(`label ${i} covers ${other.outerHTML.slice(0, 80)}`);
      }
    }
    return problems;
  });
}

for (const { name, machine, bytes, labels } of programs) {
  test(`${machine}: the labels for ${name} cover nothing`, async ({ page }) => {
    for (const width of [1440, 1024, 360]) {
      await page.setViewportSize({ width, height: 900 });
      await openMachine(page, machine);
      await loadMemFile(page, machine === 'cesar' ? 'C16' : 'RMS', bytes);
      await step(page).click();
      const shown = page.locator('.amo-label');
      await expect(shown).toHaveCount(labels.length);
      expect((await shown.allTextContents()).map((text) => text.trim()).sort()).toEqual(labels);
      expect(await covered(page), `at ${width}px`).toEqual([]);
    }
  });
}

/** The cells where each line starts and ends, in the order of the labels. */
async function ends(page: Page): Promise<string[]> {
  return page.evaluate(() => {
    const box = document.querySelector('.amo')!.getBoundingClientRect();
    const cells = [...document.querySelectorAll('[data-addr]')];
    const at = (x: string, y: string): string =>
      cells
        .find((cell) => {
          const { left, right, top, bottom } = cell.getBoundingClientRect();
          const [px, py] = [box.left + Number(x), box.top + Number(y)];
          return px > left && px < right && py > top && py < bottom;
        })!
        .getAttribute('data-addr')!;
    return [...document.querySelectorAll('.amo-line')].map((line) => {
      const [, x1, y1, , , , x2, y2] = line.getAttribute('d')!.split(' ') as string[];
      return `${at(x1!, y1!)} → ${at(x2!, y2!)}`;
    });
  });
}

test('ramses: JSR shows the return address going into the routine', async ({ page }) => {
  await openMachine(page, 'ramses');
  const program = Array(0x50).fill(0) as number[];
  program.splice(0x10, 2, 0xc0, 0x40); // JSR 40
  program.splice(0x41, 2, 0x81, 0x40); // JMP 40,I returns
  await loadMemFile(page, 'RMS', program);
  for (let i = 0; i < 0x11; i++) await step(page).click();
  await expect(cell(page, 0x40)).toHaveText('12');
  await expect(page.locator('.amo-line')).toHaveCount(2);
  expect((await ends(page)).sort()).toEqual(['17 → 64', '18 → 64']);
  await step(page).click();
  await expect(cell(page, 0x12)).toHaveClass(/mcell-pc/);
  await expect(page.locator('.amo-line')).toHaveCount(1);
  expect(await ends(page)).toEqual(['66 → 18']);
});

test('cesar: an arrow for each operand that is in memory', async ({ page }) => {
  await openMachine(page, 'cesar');
  // MOV #64, R1; MOV #96, R2; MOV (R1)+, (R2)+; CMP 16(R1), R2
  await loadMemFile(
    page,
    'C16',
    [
      [0x93, 0xc1, 0x00, 0x40],
      [0x93, 0xc2, 0x00, 0x60],
      [0x92, 0x4a],
      [0xc6, 0x42, 0x00, 0x10],
    ].flat(),
  );
  await step(page).click();
  await expect(page.locator('.amo-line')).toHaveCount(1);
  expect(await ends(page), 'an immediate is in the instruction itself').toEqual(['0 → 2']);
  await step(page).click();
  await step(page).click();
  await expect(page.locator('.amo-line')).toHaveCount(2);
  expect((await ends(page)).sort()).toEqual(['8 → 64', '9 → 96']);
  await step(page).click();
  await expect(page.locator('.amo-line')).toHaveCount(1);
  expect(await ends(page)).toEqual(['12 → 82']);

  await button(page, /^FFxx$/).click(); // the cells are on another page
  await expect(page.locator('.amo-line')).toHaveCount(0);
});

import { expect, test, type Page } from '@playwright/test';
import {
  button,
  closeDrawer,
  loadSample,
  machines,
  openDrawer,
  openMachine,
  step,
} from './helpers';

// Nothing may be cut, cover something else or make the page scroll sideways.

async function resize(page: Page, width: number, height: number): Promise<void> {
  await page.setViewportSize({ width, height });
  await page.waitForFunction((w) => window.innerWidth === w, width);
}

const pages = machines.flatMap((machine) => [`/${machine}`, `/manuals/${machine}`]);
for (const path of ['/', ...pages]) {
  test(`${path} does not scroll sideways, and logs no errors`, async ({ page }) => {
    const errors: string[] = [];
    page.on('console', (message) => message.type() === 'error' && errors.push(message.text()));
    page.on('pageerror', (error) => errors.push(error.message));
    await page.goto(path, { waitUntil: 'networkidle' });
    for (const [width, height] of [
      [375, 812],
      [768, 1024],
      [1440, 900],
    ] as const) {
      await resize(page, width, height);
      const content = await page.evaluate(() => document.documentElement.scrollWidth);
      expect(content, `at ${width}px`).toBeLessThanOrEqual(width);
    }
    expect(errors).toEqual([]);
  });
}

test('the header of the first page holds what is in it', async ({ page }) => {
  await page.goto('/');
  for (const width of [360, 412, 641, 768, 1440]) {
    await resize(page, width, 900);
    const outside = await page.evaluate(() => {
      const header = document.querySelector('.masthead')!;
      const { left, right } = header.getBoundingClientRect();
      const boxes = [...header.querySelectorAll('*')].flatMap((e) => [...e.getClientRects()]);
      return boxes.filter((box) => box.left < left || box.right > right).length;
    });
    expect(outside, `at ${width}px`).toBe(0);
  }
});

/** What is cut or covered on a machine page at its current width. */
async function problems(page: Page): Promise<string[]> {
  return page.evaluate(() => {
    const found = new Set<string>();
    for (const element of document.querySelectorAll<HTMLElement>('.chassis *')) {
      if (element.closest('svg') || element.scrollWidth <= element.clientWidth + 1) continue;
      if (element.clientWidth === 0) continue;
      // A box that scrolls may hold more than it shows. A row that ends in "…" has
      // the full text in its tooltip. A register must always show all its digits.
      const { overflowX, textOverflow } = getComputedStyle(element);
      if (overflowX === 'auto' || overflowX === 'scroll') continue;
      if (textOverflow === 'ellipsis' && element.closest('[title]:not([title=""])')) continue;
      found.add(`${element.className} is ${element.scrollWidth - element.clientWidth}px too wide`);
    }

    const grid = document.querySelector('.mem-grid')!.getBoundingClientRect();
    for (const tile of document.querySelectorAll('.reg-tile')) {
      const { left, right, top, bottom } = tile.getBoundingClientRect();
      const apart = right <= grid.left || bottom <= grid.top || left >= grid.right;
      if (!apart && top < grid.bottom) found.add('a register covers the memory');
    }

    for (const list of ['.disasm-row', '.src-row']) {
      const rows = [...document.querySelectorAll(list)];
      const heights = rows.map((row) => row.getBoundingClientRect().height);
      const difference = Math.max(...heights) - Math.min(...heights);
      if (difference > 2) found.add(`a ${list} is ${difference}px higher than another`);
    }
    return [...found];
  });
}

for (const machine of machines) {
  // Sampling a few widths missed a broken band between 1025 and 1200 once.
  test(`${machine}: nothing is cut or covered at any width`, async ({ page }) => {
    await openMachine(page, machine);
    await step(page).click();
    const widths = Array.from({ length: 26 }, (_, i) => 1000 + i * 20);
    for (const width of [360, 768, ...widths, 1159, 1161, 1199, 1201, 1239, 1241]) {
      await resize(page, width, 900);
      expect(await problems(page), `at ${width}px`).toEqual([]);
    }
  });

  // A long label may end in "…", but not the instruction.
  test(`${machine}: the disassembly shows every instruction whole`, async ({ page }) => {
    await openMachine(page, machine);
    const samples = page.locator('.sd-select option');
    for (const id of await samples.evaluateAll((all) => all.map((o) => o.getAttribute('value')!))) {
      await loadSample(page, id);
      for (const width of [412, 1024, 1241, 1440]) {
        await resize(page, width, 900);
        if (width === 412) await button(page, /^(DISASM|PROGRAM)$/).click();
        const cut = await page.locator('.disasm-mnem').evaluateAll((all) => {
          const text = document.createRange();
          return all.flatMap((e) => {
            text.selectNodeContents(e); // scrollWidth is rounded, and a fraction already cuts
            const missing = text.getBoundingClientRect().width - e.getBoundingClientRect().width;
            return missing > 0.05 ? [e.textContent] : [];
          });
        });
        expect(cut, `${id} at ${width}px`).toEqual([]);
      }
    }
  });

  test(`${machine}: the buttons stay in place from step to step`, async ({ page }) => {
    await openMachine(page, machine);
    const top = () => step(page).evaluate((e) => e.getBoundingClientRect().top + window.scrollY);
    const before = await top();
    for (let i = 0; i < 5; i++) {
      await step(page).click();
      expect(await top(), `after ${i + 1} steps`).toBe(before);
    }
  });

  // The rows of the grid are laid out one by one, so their columns can drift apart.
  test(`${machine}: the memory grid fits its card on a phone`, async ({ page }) => {
    await resize(page, 375, 812);
    await openMachine(page, machine);
    await button(page, /^MEMORY$/).click();
    for (const base of [/^HEX$/, /^DEC$/]) {
      await openDrawer(page);
      await button(page, base).click();
      await closeDrawer(page);
      const wrong = await page.evaluate(async () => {
        await document.fonts.ready;
        const box = (element: Element) => element.getBoundingClientRect();
        const { right } = box(document.querySelector('.mem-grid')!);
        const heads = [...document.querySelectorAll('.mhead')].map(box);
        return [...document.querySelectorAll('.mcell')].filter((element, i) => {
          const cell = box(element);
          const text = box(element.querySelector('.mcell-val')!);
          const aligned = Math.abs(cell.left - heads[i % 16]!.left) <= 0.5;
          return cell.right > right || !aligned || text.width > cell.width;
        }).length;
      });
      expect(wrong, `cells that do not fit, in ${base.source}`).toBe(0);
    }
  });
}

// doc/Neander.md and doc/Ramses.md ask for it: "scrolling defeats the teaching
// purpose of Neander". Cesar has too many panels.
for (const machine of ['neander', 'ramses'] as const) {
  test(`${machine} fits on one screen`, async ({ page }) => {
    await resize(page, 1440, 900);
    await openMachine(page, machine);
    await page.evaluate(() => document.fonts.ready);
    for (let i = 0; i < 4; i++) {
      const height = await page.evaluate(() => document.documentElement.scrollHeight);
      expect(height, `after ${i} steps`).toBeLessThanOrEqual(900);
      await step(page).click();
    }
  });
}

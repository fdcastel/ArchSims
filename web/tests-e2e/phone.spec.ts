import { devices, expect, test, type Page } from '@playwright/test';
import {
  button,
  cell,
  closeDrawer,
  haltLamp,
  loadMemFile,
  loadSample,
  machines,
  openDrawer,
  openMachine,
  register,
  type MachineName,
} from './helpers';

// The panels on a phone (src/styles/phone.css): everything on one screen, with a
// switch for the part that has no room.

// 412 x 743 is what a page gets on a Galaxy S24 Ultra, below the bars of the browser.
const phone = { width: 412, height: 743 };
test.use({ ...devices['Galaxy S24'], viewport: phone, deviceScaleFactor: 1 });

const step = (page: Page) => page.getByRole('button', { name: 'STEP', exact: true });
const speed = (page: Page) => page.getByRole('button', { name: /SPEED$/ });
const view = (page: Page, name: string) =>
  page.locator('.view-switch').getByRole('button', { name, exact: true });
const editor = (page: Page) => page.getByRole('textbox', { name: 'Program source' });

/** What the switch offers, the first one being what opens, and the panel of each. */
const views: Record<MachineName, Record<string, string>> = {
  neander: { MEMORY: '.mem-wrap', PROGRAM: '.disasm' },
  ahmes: { MEMORY: '.mem-wrap', PROGRAM: '.disasm' },
  ramses: { PROGRAM: '.src', MEMORY: '.mem-wrap', DISASM: '.disasm' },
  cesar: {
    PROGRAM: '.src',
    MEMORY: '.mem-wrap',
    DISASM: '.disasm',
    STACK: '.stack',
    KEYS: '.kbd',
  },
};

/** What is cut, covered, too small for a finger or not on the screen. */
async function problems(page: Page, screens: number): Promise<string[]> {
  return page.evaluate((screens) => {
    const found = new Set<string>();
    const shown = [...document.querySelectorAll<HTMLElement>('.chassis *')].filter(
      (e) => e.clientWidth > 0 && !e.closest('svg, .service-drawer') && e.checkVisibility(),
    );
    for (const element of shown) {
      const { overflowX, textOverflow } = getComputedStyle(element);
      const cut = element.scrollWidth > element.clientWidth + 1;
      if (cut && !['auto', 'scroll'].includes(overflowX) && textOverflow !== 'ellipsis') {
        found.add(`${element.className} is cut`);
      }
      if (element.matches('button, a, input') && element.offsetHeight < 28) {
        found.add(`${element.className} "${element.innerText}" is ${element.offsetHeight}px high`);
      }
    }
    const { scrollWidth, scrollHeight } = document.documentElement;
    if (scrollWidth > innerWidth) found.add('the page scrolls sideways');
    if (scrollHeight > innerHeight * screens) found.add(`the page is ${scrollHeight}px high`);

    // The parts, which may touch but not cover each other. On the smallest screens
    // the page scrolls: its end must come out from behind the controls.
    scrollTo(0, scrollHeight);
    const parts = shown.filter((e) =>
      e.matches(
        '.chassis-head, .reg-tile, .flag-bank, .sra, .ir-decoder, .disp, .view-switch, ' +
          '.mem-head-extra, .memory-view, .src, .disasm, .stack, .kbd, .controls',
      ),
    );
    for (const a of parts) {
      for (const b of parts) {
        if (scrollY > 0 && (a.matches('header') || b.matches('header'))) continue;
        const [x, y] = [a.getBoundingClientRect(), b.getBoundingClientRect()];
        const apart =
          x.right <= y.left + 0.5 ||
          y.right <= x.left + 0.5 ||
          x.bottom <= y.top + 0.5 ||
          y.bottom <= x.top + 0.5;
        if (a !== b && !apart) found.add(`${a.className} covers ${b.className}`);
      }
    }
    scrollTo(0, 0);
    // The "@ address" is on the same line as the bits.
    const address = document.querySelector('.ir-addr')!.getBoundingClientRect();
    for (const bit of document.querySelectorAll('.ir-bit')) {
      if (bit.getBoundingClientRect().right > address.left) found.add('a bit is under the address');
    }
    return [...found];
  }, screens);
}

for (const machine of machines) {
  test(`${machine}: fits on the screen, and shows one part at a time`, async ({ page }) => {
    await openMachine(page, machine);
    const names = Object.keys(views[machine]);
    await expect(page.locator('.view-switch button')).toHaveText(names);
    await expect(view(page, names[0]!), 'opens first').toHaveAttribute('aria-pressed', 'true');

    for (const name of names) {
      await view(page, name).tap();
      await expect(page.locator('.view-switch [aria-pressed=true]')).toHaveText(name);
      for (const [other, panel] of Object.entries(views[machine])) {
        await expect(page.locator(panel), `${other} in ${name}`).toBeVisible({
          visible: other === name,
        });
      }
      await step(page).tap();
      expect(await problems(page, 1), name).toEqual([]);
    }
  });

  test(`${machine}: works on a small phone, and on its side`, async ({ page }) => {
    await openMachine(page, machine);
    for (const [width, height] of [
      [360, 640],
      [891, 380],
      [740, 340],
    ] as const) {
      await page.setViewportSize({ width, height });
      for (const name of Object.keys(views[machine])) {
        await view(page, name).tap();
        await step(page).tap();
        // The smallest screens may scroll a little.
        expect(await problems(page, 1.2), `${name} at ${width} x ${height}`).toEqual([]);
      }
    }
  });

  test(`${machine}: the service panel leads everywhere`, async ({ page }) => {
    await openMachine(page, machine);
    await openDrawer(page);
    const links = page.getByRole('navigation', { name: 'Machines' }).getByRole('link');
    await expect(links).toHaveText(['NEANDER', 'AHMES', 'RAMSES', 'CESAR', 'HOME', 'MANUAL']);
    await expect(links.and(page.locator('[aria-current=page]'))).toHaveText(machine.toUpperCase());
    await links.filter({ hasText: 'MANUAL' }).tap();
    await expect(page).toHaveURL(new RegExp(`/manuals/${machine}/?$`));
  });
}

test('one button changes the speed', async ({ page }) => {
  await openMachine(page, 'neander');
  for (const label of ['10 Hz', '100 Hz', 'MAX', '1 Hz', '10 Hz', '100 Hz']) {
    await expect(speed(page)).toHaveText(new RegExp(`^${label}\\s*SPEED$`));
    await speed(page).tap();
  }
  await page.getByRole('button', { name: 'RUN', exact: true }).tap();
  await expect(haltLamp(page)).toHaveClass(/lamp-on/);
  await expect(register(page, 'AC')).toHaveText('1E');
});

test('NEW on Neander goes to the memory, ready to type', async ({ page }) => {
  await openMachine(page, 'neander');
  await view(page, 'PROGRAM').tap();
  await button(page, /^NEW$/).tap();
  await expect(view(page, 'MEMORY')).toHaveAttribute('aria-pressed', 'true');
  await expect(page.getByRole('textbox', { name: 'Value at 00' })).toBeFocused();
  await page.keyboard.type('F0');
  await page.keyboard.press('Enter');
  await expect(cell(page, 0)).toHaveText('F0');
  expect(await problems(page, 1)).toEqual([]);
});

test('the editor gets the whole screen until the program is assembled', async ({ page }) => {
  await openMachine(page, 'cesar');
  await button(page, /^EDIT$/).tap();
  await expect(editor(page)).toBeFocused();
  for (const other of ['.reg-tile', '.disp', '.view-switch']) {
    await expect(page.locator(other).first()).toBeHidden();
  }
  const box = (await page.locator('.ed').boundingBox())!;
  expect(box.height).toBeGreaterThan(phone.height / 2);

  // The keyboard of the phone covers the lower half.
  await editor(page).fill('FOO');
  await button(page, /^ASSEMBLE$/).tap();
  for (const needed of [button(page, /^ASSEMBLE$/), page.getByText('Line 1: unknown')]) {
    const { y, height } = (await needed.boundingBox())!;
    expect(y + height).toBeLessThan(phone.height / 3);
  }

  await editor(page).fill('MOV #1234, R0\nHLT');
  await button(page, /^ASSEMBLE$/).tap();
  await expect(page.locator('.src-row')).toHaveCount(2);
  await step(page).tap();
  await expect(register(page, 'R0')).toHaveText('04D2');
});

test('the program and the memory follow PC, and the page stays', async ({ page }) => {
  await openMachine(page, 'cesar');
  await loadSample(page, 'cesar-hello');
  const inView = (selector: string) =>
    page.locator(selector).evaluate((e) => {
      const box = e.getBoundingClientRect();
      const { top, bottom } = e.closest('[data-scrolls]')!.getBoundingClientRect();
      return box.top >= top && box.bottom <= bottom;
    });
  for (let i = 0; i < 12; i++) {
    await step(page).tap();
    expect(await inView('.src-pc'), `step ${i + 1}`).toBe(true);
  }
  await expect(page.locator('.disp-screen')).toContainText('H');
  expect(await page.evaluate(() => scrollY)).toBe(0);

  await openMachine(page, 'neander');
  await loadMemFile(page, 'NDR', { 0: 0x80, 1: 0xf0, 0xf0: 0x80, 0xf1: 0x00 }); // JMP F0, JMP 0
  for (const place of ['F0', '00', 'F0']) {
    await step(page).tap();
    await expect(register(page, 'PC')).toHaveText(place);
    expect(await inView('.mcell-pc'), place).toBe(true);
  }
  expect(await page.evaluate(() => scrollY)).toBe(0);
});

test('the arrow of an operand stays on its cells when the memory scrolls', async ({ page }) => {
  await openMachine(page, 'ramses');
  await view(page, 'MEMORY').tap();
  for (let i = 0; i < 6; i++) await step(page).tap();
  await expect(page.locator('.amo.visible')).toHaveCount(1);
  const start = () =>
    page.evaluate(() => {
      const line = document.querySelector<SVGPathElement>('.amo-line')!;
      const svg = line.ownerSVGElement!.getBoundingClientRect();
      const { x, y } = line.getPointAtLength(0);
      return document.elementsFromPoint(svg.left + x, svg.top + y).some((e) => {
        return e.matches('.mcell-ir, .mcell-ir *');
      });
    });
  expect(await start()).toBe(true);
  await page.locator('.memory-view').evaluate((e) => (e.scrollTop = 30));
  expect(await start()).toBe(true);
});

test('a register of a loop tells the passes left without growing', async ({ page }) => {
  await openMachine(page, 'cesar');
  await loadSample(page, 'cesar-list');
  const tiles = page.locator('.reg-tile');
  const heights = () => tiles.evaluateAll((all) => all.map((e) => (e as HTMLElement).offsetHeight));
  const before = await heights();
  for (let i = 0; i < 4; i++) await step(page).tap();
  const hint = page.locator('.reg-tile', { hasText: /^R2/ }).locator('.reg-hint');
  await expect(hint).toHaveText(/^loop · \d left$/); // for a screen reader
  expect(await hint.evaluate((e) => getComputedStyle(e, '::after').content)).toMatch(/^"×\d"$/);
  expect(await heights()).toEqual(before);
});

test('an unused stack says so', async ({ page }) => {
  await openMachine(page, 'cesar');
  await view(page, 'STACK').tap();
  await expect(page.locator('.stack')).toContainText('The program has not used the stack yet.');
  await expect(page.locator('.stack-row')).toHaveCount(0);
});

test.describe('SHARE', () => {
  // The menu belongs to the system, so a test cannot open it: this keeps what the
  // page gives to it, and answers as the student would.
  const shareMenu = (page: Page, answer: 'sent' | 'closed' | 'broken') =>
    page.addInitScript((answer) => {
      const shared: ShareData[] = [];
      Object.assign(window, { shared });
      navigator.canShare = () => true;
      navigator.share = async (data) => {
        shared.push(data!);
        if (answer === 'closed') throw new DOMException('', 'AbortError');
        if (answer === 'broken') throw new DOMException('', 'NotAllowedError');
      };
    }, answer);
  const shared = (page: Page) =>
    page.evaluate(() => (window as unknown as { shared: ShareData[] }).shared);

  for (const answer of ['sent', 'closed', 'broken'] as const) {
    test(`opens the menu of the phone: ${answer}`, async ({ page }) => {
      await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
      await shareMenu(page, answer);
      await openMachine(page, 'neander');
      await view(page, 'PROGRAM').tap();
      await button(page, /^SHARE$/).tap();
      await expect.poll(async () => (await shared(page)).length).toBe(1);
      const { title, url } = (await shared(page))[0]!;
      expect(title).toContain('NEANDER');
      expect(url).toMatch(/\/neander\/?#m=/);
      // The link is copied only when there is no menu.
      const status = page.locator('.disasm .link-status');
      if (answer === 'broken') {
        await expect(status).toHaveText('Link copied');
      } else {
        await page.waitForTimeout(300); // a copy takes less, and its message goes away later
        expect(await status.textContent()).toBe('');
      }
    });
  }

  test('copies the link on a phone without that menu', async ({ page }) => {
    await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
    await page.addInitScript(() => Object.assign(navigator, { canShare: undefined }));
    await openMachine(page, 'ramses');
    await speed(page).tap();
    await button(page, /^SHARE$/).tap();
    await expect(page.locator('.src .link-status')).toHaveText('Link copied');
    const link = await page.evaluate(() => navigator.clipboard.readText());
    expect(link).toMatch(/\/ramses\/?#p=.*&speed=100$/);
  });
});

test('closing the service panel comes back to the same part', async ({ page }) => {
  await openMachine(page, 'cesar');
  await view(page, 'KEYS').tap();
  await openDrawer(page);
  await closeDrawer(page);
  await expect(page.locator('.kbd')).toBeVisible();
});

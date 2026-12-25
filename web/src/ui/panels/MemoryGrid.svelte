<script lang="ts">
  import { tick, type Snippet } from 'svelte';
  import Etch from '../primitives/Etch.svelte';
  import { handleArrowKeys } from './arrow-keys';
  import { formatByte, fmtHex, fmtHex1, fmtHex2, parseByte } from './format';
  import type { Base } from '../../stores/tweaks';

  interface Props {
    bytes: Uint8Array;
    base: Base;
    pc: number;
    irStart?: number;
    irSize?: number;
    lastRead?: number | null;
    lastWrite?: number | null;
    effAddr?: number | null;
    breakpoints?: ReadonlySet<number>;
    onToggleBreakpoint?: (addr: number) => void;
    /** Addresses marked as data. */
    data?: ReadonlySet<number>;
    onMarkData?: (from: number, to: number, isData: boolean) => void;
    onEdit?: (addr: number, value: number) => void;
    pageStart?: number;
    title?: string;
    addrDigits?: 2 | 4;
    /** Addresses in this range (inclusive lo..hi) render with an MMIO indicator. */
    mmioRange?: { lo: number; hi: number } | null;
    /** A message under the grid. */
    notice?: string;
    /** More buttons under the grid. */
    children?: Snippet;
  }

  let {
    bytes,
    base,
    pc,
    irStart = -1,
    irSize = 1,
    lastRead = null,
    lastWrite = null,
    effAddr = null,
    breakpoints,
    onToggleBreakpoint,
    data = new Set<number>(),
    onMarkData,
    onEdit,
    pageStart = 0,
    title = 'MEMORY · 256 BYTES',
    addrDigits = 2,
    mmioRange = null,
    notice = '',
    children,
  }: Props = $props();

  const bps = $derived(breakpoints ?? new Set<number>());

  // What a click on a cell does.
  let tool = $state<'breakpoint' | 'data' | 'value'>('breakpoint');
  let lastMarked: number | null = null;

  function use(addr: number, { shiftKey }: { shiftKey: boolean }): void {
    if (tool === 'breakpoint') {
      onToggleBreakpoint?.(addr);
    } else if (tool === 'value') {
      void editNext(addr);
    } else if (shiftKey && lastMarked !== null) {
      onMarkData?.(lastMarked, addr, data.has(lastMarked));
      lastMarked = addr;
    } else {
      onMarkData?.(addr, addr, !data.has(addr));
      lastMarked = addr;
    }
  }

  const onPage = (addr: number): boolean => addr >= pageStart && addr < pageStart + 256;

  // The cell that Tab goes to: the one focused last, while its page is shown.
  let lastFocused = $state(-1);
  const tabStop = $derived(onPage(lastFocused) ? lastFocused : pageStart);

  // The value box: its cell, and what was typed for it and not written yet.
  let lastEdited = $state(-1);
  const edited = $derived(onPage(lastEdited) ? lastEdited : pageStart);
  let typed = $state<{ addr: number; text: string } | null>(null);
  const draft = $derived(typed?.addr === edited ? typed.text : null);
  let problem = $state('');
  let box: HTMLInputElement | null = $state(null);
  const nextAddr = $derived(Math.min(edited + 1, pageStart + 255));

  /** Writes what was typed, if it is a byte, and goes to another cell. */
  async function editNext(addr: number): Promise<void> {
    if (draft !== null) {
      const value = parseByte(draft, base);
      if (value === null) {
        problem = base === 'hex' ? 'Type a value from 00 to FF.' : 'Type a value from 0 to 255.';
        box?.focus();
        return;
      }
      onEdit?.(edited, value);
    }
    if (onPage(addr)) lastEdited = addr;
    await showByte();
  }

  /** Chooses VALUE and goes to a cell. */
  export async function editFrom(addr: number): Promise<void> {
    tool = 'value';
    lastEdited = addr;
    await showByte();
  }

  /** Shows the byte in memory, selected, so that typing replaces it. */
  async function showByte(): Promise<void> {
    typed = null;
    problem = '';
    await tick();
    box?.focus();
    box?.select();
  }

  // Arrows go around the grid. Left and right stay in the text once it was changed.
  const MOVES: Record<string, number> = {
    ArrowUp: -16,
    ArrowDown: 16,
    ArrowLeft: -1,
    ArrowRight: 1,
  };

  function handleBoxKey(event: KeyboardEvent): void {
    if (event.ctrlKey || event.altKey || event.metaKey || event.shiftKey) return;
    const move = MOVES[event.key];
    if (event.key === 'Escape') void showByte();
    else if (move && (draft === null || Math.abs(move) === 16)) void editNext(edited + move);
    else return;
    event.preventDefault();
  }

  const rows = $derived(() => {
    const out: number[][] = [];
    const end = Math.min(pageStart + 256, bytes.length);
    for (let row = pageStart; row < end; row += 16) {
      const cols: number[] = [];
      for (let c = 0; c < 16; c += 1) cols.push(row + c);
      out.push(cols);
    }
    return out;
  });

  function classFor(addr: number): string {
    if (addr >= bytes.length) return 'mcell mcell-oob';
    const v = bytes[addr] ?? 0;
    const isPC = addr === pc;
    const isIrStart = irStart >= 0 && addr === irStart;
    const isIrSpan = irStart >= 0 && addr >= irStart && addr < irStart + irSize;
    const isRead = lastRead !== null && addr === lastRead;
    const isWrite = lastWrite !== null && addr === lastWrite;
    const isEff = effAddr !== null && addr === effAddr;
    const isBP = bps.has(addr);
    const isMmio = mmioRange !== null && addr >= mmioRange.lo && addr <= mmioRange.hi;
    const classes = ['mcell'];
    if (v === 0) classes.push('mcell-zero');
    if (isMmio) classes.push('mcell-mmio');
    if (data.has(addr)) classes.push('mcell-data');
    if (isIrSpan) classes.push('mcell-ir');
    if (isIrStart) classes.push('mcell-ir-start');
    if (isRead && !isWrite) classes.push('mcell-read');
    if (isWrite) classes.push('mcell-write');
    if (isEff) classes.push('mcell-eff');
    if (isPC) classes.push('mcell-pc');
    if (isBP) classes.push('mcell-bp');
    if (tool === 'value' && addr === edited) classes.push('mcell-edited');
    return classes.join(' ');
  }

  function rowLabel(addr: number): string {
    const rowDigits = Math.max(1, addrDigits - 1);
    return (addr >> 4).toString(16).toUpperCase().padStart(rowDigits, '0');
  }
</script>

<div class={['mem-wrap', { 'wide-addr': addrDigits === 4 }]}>
  <div class="mem-head">
    <Etch>{title}</Etch>
    <div class="mem-legend">
      <span class="lg lg-pc">PC</span>
      <span class="lg lg-ir">IR</span>
      <span class="lg lg-read">READ</span>
      <span class="lg lg-write">WRITE</span>
      <span class="lg lg-bp">BP</span>
      <span class="lg lg-data">DATA</span>
      {#if mmioRange}
        <span class="lg lg-mmio">MMIO</span>
      {/if}
    </div>
  </div>
  <div class="mem-grid" data-arrow-keys>
    <div class="mrow mrow-header">
      <div class="mrow-label mrow-label-corner"></div>
      {#each Array.from({ length: 16 }, (_, c) => c) as c (c)}
        <div class="mhead">{fmtHex1(c)}</div>
      {/each}
    </div>
    {#each rows() as row (row[0])}
      <div class="mrow">
        <div class="mrow-label">{rowLabel(row[0] ?? 0)}<span class="mrow-label-zero">0</span></div>
        {#each row as addr (addr)}
          <div
            class={classFor(addr)}
            data-addr={addr}
            onmousedown={(e) => e.shiftKey && e.preventDefault()}
            onclick={(e) => use(addr, e)}
            onkeydown={(e) => handleArrowKeys(e, () => use(addr, e), 16)}
            onfocus={() => (lastFocused = addr)}
            role="button"
            aria-pressed={tool === 'value'
              ? addr === edited
              : (tool === 'data' ? data : bps).has(addr)}
            tabindex={addr === tabStop ? 0 : -1}
            title={`addr ${fmtHex(addr, addrDigits)} (${addr})  value ${fmtHex2(bytes[addr] ?? 0)} / ${bytes[addr] ?? 0}${data.has(addr) ? '  data' : ''}`}
          >
            <span class="mcell-val">{formatByte(bytes[addr] ?? 0, base)}</span>
          </div>
        {/each}
      </div>
    {/each}
  </div>
  <div class="mem-tools" role="group" aria-label="What a click on a cell does">
    <span>CLICK SETS</span>
    <button
      type="button"
      class={['mem-tool', { 'mem-tool-on': tool === 'breakpoint' }]}
      aria-pressed={tool === 'breakpoint'}
      onclick={() => (tool = 'breakpoint')}
    >
      BREAKPOINT
    </button>
    <button
      type="button"
      class={['mem-tool', { 'mem-tool-on': tool === 'data' }]}
      aria-pressed={tool === 'data'}
      title="Shows a byte as data and not as an instruction. Shift+click marks up to there."
      onclick={() => (tool = 'data')}
    >
      DATA
    </button>
    <button
      type="button"
      class={['mem-tool', { 'mem-tool-on': tool === 'value' }]}
      aria-pressed={tool === 'value'}
      title="Changes the bytes in memory. Enter writes the value and goes to the next cell."
      onclick={() => (tool = 'value')}
    >
      VALUE
    </button>
    {#if tool === 'value'}
      <form
        class="mem-edit"
        onsubmit={(e) => {
          e.preventDefault();
          void editNext(nextAddr);
        }}
      >
        <span>{fmtHex(edited, addrDigits)}</span>
        <input
          bind:this={box}
          type="text"
          value={draft ?? formatByte(bytes[edited] ?? 0, base)}
          oninput={(e) => {
            typed = { addr: edited, text: e.currentTarget.value };
            problem = '';
          }}
          onfocus={(e) => e.currentTarget.select()}
          onkeydown={handleBoxKey}
          inputmode={base === 'hex' ? 'text' : 'numeric'}
          enterkeyhint="next"
          maxlength={base === 'hex' ? 2 : 3}
          autocomplete="off"
          autocapitalize="characters"
          spellcheck="false"
          aria-label={`Value at ${fmtHex(edited, addrDigits)}`}
          aria-invalid={problem !== ''}
          aria-describedby="mem-problem"
        />
        <button type="submit" class="mem-tool">ENTER → {fmtHex(nextAddr, addrDigits)}</button>
      </form>
    {/if}
    {@render children?.()}
  </div>
  <div id="mem-problem" role="alert">
    {#if problem || notice}<p class="mem-problem">{problem || notice}</p>{/if}
  </div>
</div>

<style>
  .mem-wrap {
    background: var(--chassis-2);
    border: 1px solid var(--chassis-edge);
    border-radius: 6px;
    padding: 12px;
  }
  .mem-head {
    display: flex;
    justify-content: space-between;
    align-items: center;
    margin-bottom: 10px;
  }
  .mem-legend {
    display: flex;
    gap: 6px;
    font-size: 9px;
    letter-spacing: 0.16em;
  }
  .lg {
    padding: 2px 5px;
    border-radius: 3px;
    color: var(--silk-dim);
    border: 1px solid rgba(255, 255, 255, 0.08);
  }
  .lg-pc {
    color: var(--accent);
    border-color: var(--accent);
  }
  .lg-ir {
    color: #9bbcff;
    border-color: #4c7adf;
  }
  .lg-read {
    color: #8dfbbf;
    border-color: rgba(93, 251, 155, 0.4);
  }
  .lg-write {
    color: #ffb4b4;
    border-color: rgba(239, 68, 68, 0.5);
  }
  .lg-bp {
    color: #ff8a9a;
    border-color: rgba(239, 68, 130, 0.4);
  }
  .lg-data {
    color: #ffcf8a;
    border-color: rgba(255, 207, 138, 0.5);
    border-style: dashed;
  }
  .mem-tools {
    display: flex;
    flex-wrap: wrap;
    align-items: center;
    gap: 6px;
    margin-top: 8px;
    font-size: 9px;
    letter-spacing: 0.16em;
    color: var(--silk-dim);
  }
  .mem-tools :global(.mem-more) {
    display: flex;
    gap: 6px;
    margin-left: auto;
  }
  .mem-tools :global(.mem-tool) {
    min-height: 24px;
    padding: 3px 8px;
    background: rgba(0, 0, 0, 0.3);
    border: 1px solid var(--chassis-edge);
    border-radius: 3px;
    color: var(--silk-dim);
    font-size: 9px;
    letter-spacing: 0.12em;
    cursor: pointer;
  }
  .mem-tools :global(.mem-tool:hover) {
    color: var(--silk);
  }
  .mem-tools .mem-tool.mem-tool-on {
    background: var(--accent);
    border-color: var(--accent);
    color: #0a0806;
  }
  .mem-edit {
    display: flex;
    align-items: center;
    gap: 9px;
    margin-left: 10px;
  }
  .mem-edit input {
    width: 4ch;
    box-sizing: content-box;
    height: 22px;
    padding: 0 6px;
    background: var(--readout-bg);
    border: 1px solid var(--silk-dim);
    border-radius: 3px;
    color: var(--accent);
    font: inherit;
    font-size: 12px;
    text-align: center;
    text-transform: uppercase;
  }
  .mem-problem {
    margin: 8px 0 0;
    padding: 4px 10px;
    font-size: 11px;
    color: #ffd0d0;
    border-left: 2px solid var(--red);
  }
  .mem-grid {
    background: var(--readout-bg);
    border: 1px solid var(--readout-edge);
    border-radius: 6px;
    padding: 8px;
    box-shadow: inset 0 0 14px rgba(0, 0, 0, 0.5);
  }
  .mrow {
    display: grid;
    /* minmax(0, ...): each row is its own grid, so a column must not grow with
       its text or the rows would stop lining up. */
    grid-template-columns: var(--label-width, 34px) repeat(16, minmax(0, 1fr));
    gap: var(--grid-gap);
    margin-bottom: var(--grid-gap);
  }
  .mem-wrap.wide-addr {
    --label-width: 46px;
  }
  .mrow-header {
    margin-bottom: 4px;
  }
  .mrow-label,
  .mhead {
    font-size: 9px;
    letter-spacing: 0.1em;
    color: var(--silk-dim);
    display: flex;
    align-items: center;
    justify-content: center;
  }
  .mrow-label-zero {
    opacity: 0.4;
  }
  .mhead {
    padding-bottom: 2px;
  }
  .mcell {
    position: relative;
    min-height: 26px;
    display: flex;
    align-items: center;
    justify-content: center;
    background: transparent;
    color: var(--silk-dim);
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
    font-size: 11px;
    border: 1px solid rgba(255, 255, 255, 0.03);
    border-radius: 3px;
    cursor: pointer;
    transition:
      background 120ms ease,
      border-color 120ms ease;
  }
  .mcell:not(.mcell-zero) {
    color: var(--silk);
  }
  .mcell-val {
    letter-spacing: 0.04em;
  }
  .mcell-data {
    border-bottom: 1px dashed #ffcf8a;
  }
  .mcell-data .mcell-val {
    color: #ffcf8a;
  }
  .mcell:hover {
    background: rgba(255, 255, 255, 0.08);
  }
  .mcell-ir {
    background: rgba(76, 122, 223, 0.12);
  }
  .mcell-ir-start {
    border-color: #4c7adf;
    box-shadow: 0 0 0 1px rgba(76, 122, 223, 0.3);
  }
  .mcell-pc {
    background: var(--phosphor-glow);
    color: var(--silk);
    border-color: var(--accent);
    box-shadow: 0 0 0 1px var(--accent);
  }
  .mcell-read {
    background: rgba(93, 251, 155, 0.16);
    color: #8dfbbf;
  }
  .mcell-write {
    background: rgba(239, 68, 68, 0.22);
    color: #ffb4b4;
    border-color: #ef4444;
  }
  .mcell-eff {
    outline: 1px dashed rgba(231, 179, 255, 0.5);
    outline-offset: -2px;
  }
  .mcell-bp::before {
    content: '';
    position: absolute;
    top: 2px;
    right: 2px;
    width: 6px;
    height: 6px;
    border-radius: 50%;
    background: #ef4482;
    box-shadow: 0 0 4px #ef4482;
  }
  .mcell-edited {
    outline: 2px solid var(--accent);
    outline-offset: -1px;
  }
  .mcell-mmio {
    background: rgba(244, 167, 40, 0.08);
    border-color: rgba(244, 167, 40, 0.4);
  }
  .mcell-oob {
    visibility: hidden;
  }
  .lg-mmio {
    color: var(--accent);
    border-color: var(--accent);
  }

  /* Sixteen columns leave about 18px for a cell on a phone. */
  @media (max-width: 640px) {
    .mem-wrap {
      --label-width: 16px;
      --grid-gap: 1px;
      padding: 6px;
    }
    .mem-wrap.wide-addr {
      --label-width: 24px;
    }
    .mem-head {
      flex-wrap: wrap;
      margin-bottom: 20px; /* the labels of the arrows go here */
    }
    .mem-grid {
      padding: 4px;
    }
    .mrow-label {
      letter-spacing: 0;
    }
    .mcell {
      font-size: 9px;
    }
    .mcell-val {
      letter-spacing: 0;
    }
    .mem-edit {
      margin-left: 0;
    }
    /* iOS zooms the page when a text box with smaller letters gets the focus. */
    .mem-edit input {
      font-size: 16px;
    }
  }
</style>

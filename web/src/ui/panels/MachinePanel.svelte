<script lang="ts">
  import { onMount, type Snippet } from 'svelte';
  import Chassis from '../chassis/Chassis.svelte';
  import Controls from './Controls.svelte';
  import Share from './Share.svelte';
  import Disassembly from './Disassembly.svelte';
  import FlagBank from './FlagBank.svelte';
  import IRDecoder from './IRDecoder.svelte';
  import MemoryArrows from './MemoryArrows.svelte';
  import MemoryGrid from './MemoryGrid.svelte';
  import type { Machine } from './machine.svelte';
  import type { BitGroup, DisasmItem, FlagSpec, MemoryArrow, OperandRow } from './types';

  // The layout the four machines share. Each machine's own panel supplies its
  // registers and instruction decoding, and fills the slots it needs.
  interface Props {
    machine: Machine;
    title: string;
    sub: string;
    serial: string;
    /** Width of the disassembly column. */
    rightColumn: string;
    /** Height of the disassembly and source lists, which scroll. */
    listHeight?: string;
    flags: FlagSpec[];
    flagsTitle?: string;
    groups: BitGroup[];
    operands: OperandRow[];
    /** Most operand rows this machine can show, so the controls never move. */
    operandRows: number;
    effectiveAddress: number | null;
    /** Arrows that the last instruction draws in memory, such as from an operand to its address. */
    arrows?: MemoryArrow[];
    disassembly: DisasmItem[];
    disassemblyTitle?: string;
    pageStart?: number;
    memoryTitle?: string;
    mmioRange?: { lo: number; hi: number };
    /** What a phone can show besides the program and the memory, by the name in its `data-view`. */
    moreViews?: Record<string, string>;
    registers: Snippet;
    belowFlags?: Snippet;
    aboveMemory?: Snippet;
    belowMemory?: Snippet;
    belowDisassembly?: Snippet;
  }

  let {
    machine,
    title,
    sub,
    serial,
    rightColumn,
    listHeight = '340px',
    flags,
    flagsTitle,
    groups,
    operands,
    operandRows,
    effectiveAddress,
    arrows = [],
    disassembly,
    disassemblyTitle,
    pageStart = 0,
    memoryTitle,
    mmioRange,
    moreViews,
    registers,
    belowFlags,
    aboveMemory,
    belowMemory,
    belowDisassembly,
  }: Props = $props();

  const { tweaks, breakpoints, toggleBreakpoint, data, markData, edit } = $derived(machine);
  const view = $derived(machine.view);
  const instruction = $derived(view.instruction);
  const addrDigits = $derived(view.bytes.length > 256 ? 4 : 2);

  const { byteProgram } = $derived(machine);
  // The machines with an assembler show the name with the source.
  const ownName = $derived(
    byteProgram && machine.program && !machine.samples.includes(machine.program)
      ? machine.program.name
      : null,
  );

  onMount(() => byteProgram?.restore());

  // A phone shows one of these at a time. It opens where the student writes the
  // program: in memory, or as text on the machines with an assembler.
  const views = $derived(
    byteProgram
      ? { memory: 'MEMORY', disasm: 'PROGRAM' }
      : { source: 'PROGRAM', memory: 'MEMORY', disasm: 'DISASM', ...moreViews },
  );
  let chosenView = $state('');
  const shown = $derived(chosenView || Object.keys(views)[0]);

  let grid: MemoryGrid | null = $state(null);
  function startNew(): void {
    chosenView = 'memory';
    machine.clear();
    void grid?.editFrom(0);
  }

  let memoryElement: HTMLDivElement | null = $state(null);
</script>

<svelte:window onhashchange={byteProgram?.openLink} />

<Chassis {machine} {title} {sub} {serial}>
  <div
    class="panel-grid"
    data-shown={shown}
    style:--right-column={rightColumn}
    style:--list-height={listHeight}
  >
    <section class="col col-state">
      {@render registers()}
      <FlagBank {flags} title={flagsTitle} />
      {@render belowFlags?.()}
      <IRDecoder
        addr={instruction?.address ?? null}
        {addrDigits}
        {groups}
        {operands}
        minRows={operandRows}
      />
      <Controls {machine} />
    </section>

    <div class="view-switch" role="group" aria-label="What to show">
      {#each Object.entries(views) as [id, label] (id)}
        <button type="button" aria-pressed={id === shown} onclick={() => (chosenView = id)}>
          {label}
        </button>
      {/each}
    </div>

    <section class="col">
      {@render aboveMemory?.()}
      <div class="memory-view" data-view="memory" data-scrolls>
        <div class="memory" bind:this={memoryElement}>
          <MemoryGrid
            bind:this={grid}
            bytes={view.bytes}
            base={$tweaks.base}
            pc={view.pc}
            irStart={instruction?.address}
            irSize={instruction?.size}
            lastRead={view.lastRead}
            lastWrite={view.lastWrite}
            effAddr={effectiveAddress}
            {breakpoints}
            onToggleBreakpoint={toggleBreakpoint}
            {data}
            onMarkData={markData}
            onEdit={edit}
            {pageStart}
            {addrDigits}
            title={memoryTitle ?? (ownName ? `MEMORY · ${ownName.toUpperCase()}` : undefined)}
            {mmioRange}
            notice={byteProgram?.linkProblem}
          />
          {#if $tweaks.showAnnotations && arrows.length > 0}
            <MemoryArrows container={memoryElement} {arrows} {pageStart} />
          {/if}
        </div>
      </div>
      {@render belowMemory?.()}
    </section>

    <section class="col">
      <Disassembly
        items={disassembly}
        pc={view.pc}
        irAddr={instruction?.address}
        {addrDigits}
        {breakpoints}
        onToggleBreakpoint={toggleBreakpoint}
        title={disassemblyTitle ??
          ['DISASSEMBLY', machine.program?.name.toUpperCase()].filter(Boolean).join(' · ')}
      >
        {#if byteProgram}
          <div class="program-buttons">
            <button
              type="button"
              class="program-btn"
              title="Clears the memory, to write a new program."
              onclick={startNew}
            >
              NEW
            </button>
            <Share link={byteProgram.link} />
          </div>
        {/if}
      </Disassembly>
      {@render belowDisassembly?.()}
    </section>
  </div>
</Chassis>

<style>
  .panel-grid {
    display: grid;
    /* 22rem clipped the DEC+BIN row of the register tiles. */
    grid-template-columns: minmax(0, 24rem) minmax(0, 1fr) minmax(0, var(--right-column));
    gap: 14px;
    align-items: start;
  }
  /* Three columns overflow below 1200px on Cesar, the widest machine
     (measured by sweeping widths). 40px of margin covers scrollbar width. */
  @media (max-width: 1240px) {
    .panel-grid {
      grid-template-columns: 1fr;
    }
  }
  /* Only a phone has it: phone.css. */
  .view-switch {
    display: none;
  }
  .col {
    display: flex;
    flex-direction: column;
    gap: 10px;
    min-width: 0;
  }
  .col :global(.tiles) {
    display: grid;
    grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
    gap: 10px;
  }
  .memory {
    position: relative;
  }
  .col :global(.note) {
    font-size: 10px;
    letter-spacing: 0.08em;
    color: var(--silk-dim);
    padding: 8px 10px;
    background: rgba(255, 255, 255, 0.02);
    border-left: 2px solid var(--accent);
    border-radius: 3px;
  }
  .col :global(.note-key) {
    color: var(--accent);
    margin-right: 6px;
    font-weight: 700;
  }
  .col :global(.note b) {
    color: var(--silk);
  }
  .col :global(.note a) {
    color: var(--accent);
  }
  :global(.chassis.ann-off) .col :global(.note) {
    display: none;
  }
</style>

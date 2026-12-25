<script lang="ts">
  import Etch from '../primitives/Etch.svelte';
  import { handleArrowKeys } from './arrow-keys';
  import type { Machine } from './machine.svelte';

  let { machine }: { machine: Machine } = $props();

  const source = $derived(machine.program?.sourceText);
  const addrToLine = $derived(machine.program?.addrToLine ?? new Map<number, number>());

  const lines = $derived(source?.split('\n') ?? []);

  // Build line-number → lowest-address lookup (reverse of addrToLine).
  const lineToAddr = $derived.by(() => {
    const m = new Map<number, number>();
    for (const [addr, ln] of addrToLine) {
      const prev = m.get(ln);
      if (prev === undefined || addr < prev) m.set(ln, addr);
    }
    return m;
  });

  const pcLine = $derived(addrToLine.get(machine.view.pc) ?? -1);
  const irLine = $derived(addrToLine.get(machine.view.instruction?.address ?? -1) ?? -1);

  function isBreakpointLine(line1: number): boolean {
    const addr = lineToAddr.get(line1);
    if (addr === undefined) return false;
    return machine.breakpoints.has(addr);
  }

  function handleClick(line1: number): void {
    const addr = lineToAddr.get(line1);
    if (addr === undefined) return;
    machine.toggleBreakpoint(addr);
  }

  // The line that Tab goes to: the one focused last, while it has code.
  let lastFocused = $state(0);
  const tabStop = $derived(
    lineToAddr.has(lastFocused) ? lastFocused : Math.min(...lineToAddr.keys()),
  );
</script>

{#if source}
  <div class="src">
    <Etch>SOURCE · {machine.program?.name.toUpperCase()}</Etch>
    <div class="src-list" data-arrow-keys>
      {#each lines as line, i (i)}
        {const line1 = $derived(i + 1)}
        {const isPC = $derived(line1 === pcLine)}
        {const isIR = $derived(line1 === irLine)}
        {const isBP = $derived(isBreakpointLine(line1))}
        {const hasAddr = $derived(lineToAddr.has(line1))}
        <!-- svelte-ignore a11y_no_noninteractive_tabindex -->
        <div
          class={[
            'src-row',
            { 'src-pc': isPC, 'src-ir': isIR, 'src-bp': isBP, 'src-clickable': hasAddr },
          ]}
          onclick={() => handleClick(line1)}
          onkeydown={(e) => handleArrowKeys(e, () => handleClick(line1))}
          onfocus={() => (lastFocused = line1)}
          role={hasAddr ? 'button' : undefined}
          aria-pressed={hasAddr ? isBP : undefined}
          tabindex={hasAddr ? (line1 === tabStop ? 0 : -1) : undefined}
          title={line}
        >
          <span class="src-gutter">
            {#if isBP}
              <span class="src-bp-dot" aria-label="breakpoint">●</span>
            {:else if isPC}
              <span class="src-caret" aria-label="PC">▶</span>
            {/if}
          </span>
          <span class="src-ln">{line1.toString().padStart(3, ' ')}</span>
          <span class="src-text">{line.length === 0 ? ' ' : line}</span>
        </div>
      {/each}
    </div>
  </div>
{/if}

<style>
  .src {
    background: var(--chassis-2);
    border: 1px solid var(--chassis-edge);
    border-radius: 6px;
    padding: 10px 12px;
  }
  .src-list {
    max-height: var(--list-height);
    overflow-y: auto;
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
    font-size: 11px;
    margin-top: 6px;
  }
  .src-row {
    display: grid;
    grid-template-columns: 18px 36px 1fr;
    align-items: center;
    gap: 6px;
    padding: 2px 6px;
    border: 1px solid transparent;
    border-radius: 3px;
    color: var(--silk);
  }
  .src-row.src-clickable {
    cursor: pointer;
  }
  .src-row.src-clickable:hover {
    background: rgba(255, 255, 255, 0.04);
  }
  .src-gutter {
    text-align: center;
  }
  .src-caret {
    color: var(--accent);
    text-shadow: 0 0 6px var(--phosphor-glow);
  }
  .src-bp-dot {
    color: #ef4482;
    text-shadow: 0 0 4px #ef4482;
  }
  .src-ln {
    color: var(--silk-dim);
    text-align: right;
    letter-spacing: 0.06em;
  }
  /* `white-space: pre` with no overflow handling let long lines run past
     the track and get chopped mid-word by the list's clip ("; self-modi"),
     with nothing to signal that text was missing. Truncate with an ellipsis
     instead; the row's `title` carries the full line for hover. */
  .src-text {
    white-space: pre;
    color: var(--silk);
    letter-spacing: 0.04em;
    min-width: 0;
    overflow: hidden;
    text-overflow: ellipsis;
  }
  .src-pc {
    background: rgba(244, 167, 40, 0.08);
    border-color: rgba(244, 167, 40, 0.35);
  }
  .src-ir {
    background: rgba(76, 122, 223, 0.12);
    border-color: rgba(76, 122, 223, 0.4);
  }
  .src-pc.src-ir {
    background: rgba(244, 167, 40, 0.14);
    border-color: var(--accent);
  }
</style>

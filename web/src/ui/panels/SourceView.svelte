<script lang="ts">
  import { onMount, tick } from 'svelte';
  import Etch from '../primitives/Etch.svelte';
  import { handleArrowKeys } from './arrow-keys';
  import type { Machine } from './machine.svelte';
  import ProgramEditor from './ProgramEditor.svelte';

  let { machine }: { machine: Machine } = $props();

  const editor = $derived(machine.editor);
  const editing = $derived(editor !== null && editor.text !== null);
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

  let programEditor: ProgramEditor | null = $state(null);
  let editButton: HTMLButtonElement | null = $state(null);
  let newButton: HTMLButtonElement | null = $state(null);

  onMount(() => editor?.restore());

  // The button that has the focus goes away when the editor opens or closes.
  async function open(start: () => void): Promise<void> {
    start();
    await tick();
    programEditor?.focus();
  }

  let copied = $state(false);
  async function copyLink(): Promise<void> {
    const link = await editor!.link();
    try {
      await navigator.clipboard.writeText(link);
      copied = true;
      setTimeout(() => (copied = false), 3000);
    } catch {
      prompt('Copy this link:', link); // the browser does not let the page copy
    }
  }

  const focusButton = (): void => (editButton ?? newButton)?.focus();
</script>

<svelte:window onhashchange={editor?.openLink} />

<div class="src">
  {#if editor && editing}
    <Etch>SOURCE · EDITING</Etch>
    <ProgramEditor bind:this={programEditor} {editor} onClose={focusButton} />
  {:else}
    <Etch>{['SOURCE', machine.program?.name.toUpperCase()].filter(Boolean).join(' · ')}</Etch>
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
      {:else}
        <p class="src-none">The program in memory has no source text.</p>
      {/each}
    </div>
    {#if editor}
      <div class="src-buttons">
        {#if source !== undefined}
          <button
            type="button"
            class="src-btn"
            bind:this={editButton}
            onclick={() => open(editor.edit)}
          >
            EDIT
          </button>
        {/if}
        <button
          type="button"
          class="src-btn"
          bind:this={newButton}
          onclick={() => open(editor.startNew)}
        >
          NEW
        </button>
        {#if source}
          <button type="button" class="src-btn" onclick={copyLink}>COPY LINK</button>
        {/if}
        <span class="src-status" role="status">{copied ? 'Link copied' : ''}</span>
      </div>
    {/if}
  {/if}
  <div role="alert">
    {#if editor?.linkProblem}<p class="src-problem">{editor.linkProblem}</p>{/if}
  </div>
</div>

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
  .src :global(.src-problem) {
    margin: 8px 0 0;
    padding: 4px 10px;
    font-size: 11px;
    color: #ffd0d0;
    border-left: 2px solid var(--red);
  }
  .src-none {
    margin: 0;
    padding: 2px 6px;
    color: var(--silk-dim);
  }
  .src-status {
    align-self: center;
    font-size: 10px;
    color: var(--accent);
  }
  .src :global(.src-buttons) {
    display: flex;
    gap: 6px;
    margin-top: 8px;
  }
  .src :global(.src-btn) {
    background: linear-gradient(180deg, #2a2520, #161311);
    color: var(--silk);
    border: 1px solid var(--chassis-edge);
    border-radius: 3px;
    padding: 4px 10px;
    font-size: 10px;
    letter-spacing: 0.18em;
    font-weight: 700;
    cursor: pointer;
  }
  .src :global(.src-btn:hover) {
    border-color: var(--accent);
    color: var(--accent);
  }
  .src :global(.src-btn-go) {
    background: linear-gradient(180deg, #225c3a, #0f2d1c);
    color: #c5ffd9;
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
  :is(.src-pc, .src-ir) .src-ln {
    color: var(--silk);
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

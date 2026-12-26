<script lang="ts">
  import Etch from '../primitives/Etch.svelte';
  import { CesarKeyboardMemoryAddress } from '../../core/cesar';
  import { fmtHex2, fmtHex4 } from './format';

  interface Props {
    /** Receives the key (0..255). */
    onSubmit: (byte: number) => void;
    /** The program has not taken the last key yet, so no other key can go in. */
    busy: boolean;
  }

  let { onSubmit, busy }: Props = $props();

  let textValue = $state('');
  let hexValue = $state('');
  let recent = $state<string[]>([]);

  function submitByte(byte: number): void {
    onSubmit(byte);
    recent = [fmtHex2(byte), ...recent].slice(0, 6);
  }

  function handleTextSubmit(e: Event): void {
    e.preventDefault();
    if (textValue.length === 0) return;
    submitByte(textValue.charCodeAt(0) & 0xff);
    textValue = '';
  }

  function handleHexSubmit(e: Event): void {
    e.preventDefault();
    const trimmed = hexValue.trim();
    if (!trimmed) return;
    const parsed = Number.parseInt(trimmed, 16);
    if (Number.isNaN(parsed) || parsed < 0 || parsed > 0xff) return;
    submitByte(parsed);
    hexValue = '';
  }
</script>

<div class="kbd" data-view="keyboard">
  <div class="kbd-head">
    <Etch>KEYBOARD</Etch>
    <span class="kbd-target" role="status">
      {#if busy}
        BUSY UNTIL {fmtHex4(CesarKeyboardMemoryAddress)} IS CLEARED
      {:else}
        &rarr; MEM[{fmtHex4(CesarKeyboardMemoryAddress + 1)}]
      {/if}
    </span>
  </div>

  <form class="kbd-form" onsubmit={handleTextSubmit}>
    <label class="kbd-label" for="kbd-text">ASCII</label>
    <input
      id="kbd-text"
      type="text"
      class="kbd-input"
      bind:value={textValue}
      placeholder="one key, then enter"
      maxlength="1"
      autocomplete="off"
    />
    <button type="submit" class="kbd-btn" disabled={busy || textValue.length === 0}> SEND </button>
  </form>

  <form class="kbd-form" onsubmit={handleHexSubmit}>
    <label class="kbd-label" for="kbd-hex">HEX</label>
    <input
      id="kbd-hex"
      type="text"
      class="kbd-input kbd-input-hex"
      bind:value={hexValue}
      placeholder="00..FF"
      maxlength="2"
      autocomplete="off"
    />
    <button type="submit" class="kbd-btn" disabled={busy || hexValue.trim().length === 0}>
      SEND
    </button>
  </form>

  {#if recent.length > 0}
    <div class="kbd-recent">
      <span class="kbd-recent-k">RECENT</span>
      <span class="kbd-recent-v">
        {#each recent as r, i (i)}
          <span class="kbd-recent-byte">{r}</span>
        {/each}
      </span>
    </div>
  {/if}
</div>

<style>
  .kbd {
    background: var(--chassis-2);
    border: 1px solid var(--chassis-edge);
    border-radius: 6px;
    padding: 10px 12px;
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  .kbd-head {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
  }
  .kbd-target {
    font-size: 9px;
    letter-spacing: 0.16em;
    color: var(--silk-dim);
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
  }
  .kbd-form {
    display: grid;
    grid-template-columns: 48px 1fr auto;
    gap: 6px;
    align-items: center;
  }
  .kbd-label {
    font-size: 9px;
    letter-spacing: 0.2em;
    color: var(--silk-dim);
  }
  .kbd-input {
    background: var(--readout-bg);
    color: var(--accent);
    border: 1px solid var(--readout-edge);
    padding: 5px 8px;
    border-radius: 3px;
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
    font-size: 11px;
    letter-spacing: 0.06em;
  }
  .kbd-input:focus {
    outline: none;
    border-color: var(--accent);
    box-shadow: 0 0 0 1px var(--accent);
  }
  .kbd-input-hex {
    text-transform: uppercase;
    width: 4.5em;
  }
  .kbd-btn {
    background: linear-gradient(180deg, #2a2520, #161311);
    color: var(--silk);
    border: 1px solid var(--chassis-edge);
    border-radius: 3px;
    padding: 4px 10px;
    font-size: 9px;
    letter-spacing: 0.22em;
    font-weight: 700;
    cursor: pointer;
  }
  .kbd-btn:hover:not(:disabled) {
    border-color: var(--accent);
    color: var(--accent);
  }
  .kbd-btn:disabled {
    opacity: 0.4;
    cursor: not-allowed;
  }
  .kbd-recent {
    display: flex;
    align-items: center;
    gap: 8px;
    font-size: 9px;
    letter-spacing: 0.16em;
    color: var(--silk-dim);
    padding-top: 4px;
    border-top: 1px dashed rgba(255, 255, 255, 0.05);
  }
  .kbd-recent-v {
    display: flex;
    gap: 4px;
  }
  .kbd-recent-byte {
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
    padding: 2px 5px;
    background: rgba(0, 0, 0, 0.3);
    border: 1px solid var(--chassis-edge);
    border-radius: 2px;
    color: var(--silk);
  }
</style>

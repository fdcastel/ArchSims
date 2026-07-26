<script lang="ts">
  import Segmented from '../primitives/Segmented.svelte';

  type Accent = 'amber' | 'green' | 'ink' | 'dim';

  interface Props {
    name: string;
    value: number;
    width?: 8 | 16;
    active?: boolean;
    accent?: Accent;
    hint?: string;
  }

  let {
    name,
    value,
    width = 8,
    active = false,
    accent = 'amber',
    hint = '',
  }: Props = $props();

  const mask = $derived(width === 16 ? 0xffff : 0xff);
  const masked = $derived(value & mask);
  const hex = $derived(
    masked.toString(16).toUpperCase().padStart(width === 16 ? 4 : 2, '0'),
  );
  const dec = $derived(String(masked).padStart(width === 16 ? 5 : 3, '0'));
  const bin = $derived(masked.toString(2).padStart(width, '0'));
  const signedVal = $derived(
    width === 16 && masked >= 0x8000 ? masked - 0x10000 : masked,
  );
  const signed = $derived(String(signedVal).padStart(width === 16 ? 6 : 4, ' '));
</script>

<div class="reg-tile" class:reg-active={active}>
  <div class="reg-head">
    <span class="reg-name">{name}</span>
    {#if hint}
      <span class="reg-hint">{hint}</span>
    {/if}
  </div>
  <div class="reg-value">
    <Segmented text={hex} size="xl" color={accent} />
  </div>
  <div class="reg-sub-row">
    <div class="reg-sub">
      <span class="reg-sub-key">DEC</span>
      <Segmented text={dec} size="sm" color="dim" />
    </div>
    <div class="reg-sub">
      {#if width === 16}
        <span class="reg-sub-key">±</span>
        <Segmented text={signed} size="sm" color="dim" />
      {:else}
        <span class="reg-sub-key">BIN</span>
        <Segmented text={bin} size="sm" color="dim" />
      {/if}
    </div>
  </div>
</div>

<style>
  .reg-tile {
    background: var(--chassis-2);
    border: 1px solid var(--chassis-edge);
    border-radius: 6px;
    padding: 10px 12px;
    box-shadow: inset 0 1px 0 rgba(255, 255, 255, 0.04);
    transition: border-color 160ms ease;
    /* `min-width: 0` lets the tile shrink inside its grid track (P7-05).
       P8-05 removed the accompanying `overflow: hidden`: it stopped the tiles
       overlapping the memory grid by clipping the readouts instead, which
       silently rendered wrong values (Cesar 0x1000 → "100"). The column is now
       wide enough for the content, and register-fit.spec.ts fails loudly if a
       tile ever overflows again — better a red test than a clipped digit. */
    min-width: 0;
  }
  .reg-tile.reg-active {
    border-color: var(--accent);
    box-shadow:
      inset 0 1px 0 rgba(255, 255, 255, 0.06),
      0 0 0 1px rgba(244, 167, 40, 0.25);
  }
  .reg-head {
    display: flex;
    justify-content: space-between;
    align-items: baseline;
    margin-bottom: 4px;
  }
  .reg-name {
    font-size: 11px;
    letter-spacing: 0.26em;
    color: var(--silk-etch);
    font-weight: 700;
  }
  .reg-hint {
    font-size: 9px;
    letter-spacing: 0.14em;
    color: var(--silk-dim);
    text-transform: uppercase;
  }
  .reg-value {
    padding: 4px 0 6px;
  }
  /* P8-13 follow-up: `DEC nnn  BIN nnnnnnnn` measured 163px inside a 161px tile
     on CI (Ubuntu) while fitting on Windows — FreeType and DirectWrite round
     glyph advances differently, and ~11 characters of letter-spacing is enough
     for the difference to accumulate past a 2px margin. Rather than loosen the
     guard, the row now carries ~9px of real slack: tighter gaps and less
     tracking on the DEC/BIN keys. Visually indistinguishable, and it also means
     a user whose webfont request fails sees a fallback fit rather than spill. */
  .reg-sub-row {
    display: flex;
    justify-content: space-between;
    gap: 6px;
  }
  .reg-sub {
    display: flex;
    align-items: baseline;
    gap: 4px;
  }
  .reg-sub-key {
    font-size: 9px;
    letter-spacing: 0.12em;
    color: var(--silk-dim);
  }

  @media (max-width: 640px) {
    .reg-tile {
      padding: 8px 8px;
    }
    .reg-sub-row {
      flex-direction: column;
      gap: 4px;
    }
  }
</style>

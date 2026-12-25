<script lang="ts">
  export type SegmentedSize = 'xl' | 'md' | 'sm';

  interface Props {
    text: string;
    size?: SegmentedSize;
    dim?: boolean;
  }

  let { text, size = 'md', dim = false }: Props = $props();

  const chars = $derived(text.split(''));
</script>

<span
  class={[
    'segmented',
    { 'seg-xl': size === 'xl', 'seg-md': size === 'md', 'seg-sm': size === 'sm', 'seg-dim': dim },
  ]}
>
  {#each chars as c, i (i)}
    <span class={['seg-char', { 'seg-blank': c === ' ' }]}>{c}</span>
  {/each}
</span>

<style>
  .segmented {
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
    font-variant-numeric: tabular-nums;
    color: var(--phosphor);
    text-shadow:
      0 0 8px var(--phosphor-glow),
      0 0 2px var(--phosphor-glow);
    letter-spacing: 0.08em;
    display: inline-flex;
    gap: 1px;
  }

  .seg-xl {
    font-size: 42px;
    line-height: 1;
    font-weight: 600;
    letter-spacing: 0.12em;
  }
  .seg-md {
    font-size: 18px;
    line-height: 1;
    font-weight: 500;
  }
  .seg-sm {
    font-size: 11px;
    font-weight: 500;
    letter-spacing: 0.14em;
  }

  @media (max-width: 640px) {
    .seg-xl {
      font-size: 28px;
      letter-spacing: 0.08em;
    }
    .seg-sm {
      font-size: 9px;
      letter-spacing: 0.05em;
    }
  }

  .seg-dim {
    color: var(--silk-dim);
    text-shadow: none;
  }

  .seg-char.seg-blank {
    opacity: 0.2;
  }
</style>

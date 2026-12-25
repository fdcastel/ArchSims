<script lang="ts">
  interface Props {
    on?: boolean;
    /** Draws a ring around the lamp, with a short flash. */
    changed?: boolean;
    red?: boolean;
    label?: string;
    sub?: string;
  }

  let { on = false, changed = false, red = false, label = '', sub = '' }: Props = $props();
</script>

<div class="lamp-wrap">
  <div
    class={['lamp', { 'lamp-on': on, 'lamp-red': red, 'lamp-changed': changed }]}
    aria-label={label || undefined}
    role={label ? 'img' : undefined}
  ></div>
  {#if label}
    <div class="lamp-label">{label}</div>
  {/if}
  {#if sub}
    <div class="lamp-sub">{sub}</div>
  {/if}
</div>

<style>
  .lamp-wrap {
    display: flex;
    flex-direction: column;
    align-items: center;
    gap: 4px;
    min-width: 40px;
  }

  .lamp {
    width: 14px;
    height: 14px;
    border-radius: 50%;
    background: radial-gradient(circle at 35% 30%, #2a2620, #0a0806);
    border: 1px solid rgba(0, 0, 0, 0.8);
    box-shadow: inset 0 1px 1px rgba(255, 255, 255, 0.04);
    transition: all 120ms ease;
  }

  .lamp-changed {
    outline: 1px solid var(--silk);
    outline-offset: 3px;
    animation: changed 400ms ease-out;
  }
  :global(.ann-off) .lamp-changed {
    outline: none;
    animation: none;
  }
  @keyframes changed {
    from {
      outline-width: 4px;
      outline-offset: 6px;
    }
  }
  @media (prefers-reduced-motion: reduce) {
    .lamp-changed {
      animation: none;
    }
  }

  .lamp-on {
    background: radial-gradient(
      circle at 35% 30%,
      var(--phosphor-hi),
      var(--accent) 50%,
      color-mix(in srgb, var(--accent) 45%, black)
    );
    box-shadow:
      0 0 10px var(--phosphor-glow),
      0 0 2px var(--accent),
      inset 0 1px 1px rgba(255, 255, 255, 0.4);
  }

  .lamp-on.lamp-red {
    background: radial-gradient(circle at 35% 30%, #ffd0d0, #ef4444 55%, #5c0f0f);
    box-shadow:
      0 0 10px rgba(239, 68, 68, 0.55),
      0 0 2px #ef4444,
      inset 0 1px 1px rgba(255, 255, 255, 0.4);
  }

  .lamp-label {
    font-size: 10px;
    letter-spacing: 0.18em;
    color: var(--silk);
    font-weight: 600;
  }

  .lamp-sub {
    font-size: 8px;
    letter-spacing: 0.12em;
    color: var(--silk-dim);
    text-transform: uppercase;
  }
</style>

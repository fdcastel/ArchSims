<script lang="ts">
  import type { Snippet } from 'svelte';
  import type { Machine as MachineName } from '../../stores/tweaks';
  import type { Machine } from '../panels/machine.svelte';
  import ServiceDrawer from './ServiceDrawer.svelte';
  import Lamp from '../primitives/Lamp.svelte';

  interface Props {
    machine: Machine;
    title: string;
    sub: string;
    serial: string;
    children: Snippet;
  }

  let { machine, title, sub, serial, children }: Props = $props();

  const { tweaks } = $derived(machine);
  const halted = $derived(machine.view.halted);
  let serviceOpen = $state(false);

  const MACHINE_ORDER: MachineName[] = ['neander', 'ahmes', 'ramses', 'cesar'];
</script>

<div
  class={[
    'chassis',
    {
      'chassis-amber': $tweaks.palette === 'amber',
      'chassis-green': $tweaks.palette === 'green',
      'ann-on': $tweaks.showAnnotations,
      'ann-off': !$tweaks.showAnnotations,
    },
  ]}
>
  <div class="scanlines" aria-hidden="true"></div>

  <header class="chassis-head">
    <div class="chassis-head-left">
      <div class="logo-mark" aria-hidden="true">
        <span class="logo-diamond"></span>
        <span class="logo-diamond logo-diamond-2"></span>
      </div>
      <div class="chassis-titles">
        <!-- Was a <div>, so machine pages had no headings at all and
             screen-reader users had nothing to navigate by. -->
        <h1 class="chassis-title">{title}</h1>
        <div class="chassis-sub">{sub}</div>
      </div>
    </div>
    <div class="chassis-head-right">
      <div class="power">
        <Lamp on={true} red label="PWR" />
        <Lamp on={machine.running} label="RUN" />
        <Lamp on={halted} label="HLT" />
      </div>
      <div class="serial">{serial}</div>
    </div>
  </header>

  <main class="chassis-main">
    {@render children()}
  </main>

  <footer class="chassis-foot">
    <span>MEMBRANE &middot; FRONT PANEL</span>
    <span class="chassis-foot-mid">
      {#each MACHINE_ORDER as m, i (m)}
        {#if i > 0}
          <span class="chain-sep"> &rarr; </span>
        {/if}
        {#if m === machine.name}
          <b>{m.toUpperCase()}</b>
        {:else}
          <a class="chain-link" href={`/${m}`}>{m.toUpperCase()}</a>
        {/if}
      {/each}
    </span>
    <button
      type="button"
      class={['foot-service-btn', { 'foot-service-on': serviceOpen }]}
      onclick={() => (serviceOpen = !serviceOpen)}
      title="Open service panel"
    >
      <span class="foot-service-icon" aria-hidden="true">⌘</span>
      <span>SERVICE PANEL</span>
    </button>
  </footer>

  <ServiceDrawer {machine} bind:open={serviceOpen} />
</div>

<style>
  .chassis-head {
    display: flex;
    justify-content: space-between;
    align-items: center;
    padding: 14px 20px;
    border: 1px solid var(--chassis-edge);
    border-radius: 8px;
    background:
      linear-gradient(180deg, rgba(255, 255, 255, 0.04), rgba(0, 0, 0, 0.1)), var(--chassis-2);
    box-shadow:
      inset 0 1px 0 rgba(255, 255, 255, 0.05),
      0 2px 0 var(--chassis-edge);
    margin-bottom: 16px;
  }

  .chassis-head-left {
    display: flex;
    align-items: center;
    gap: 16px;
  }
  .logo-mark {
    flex-shrink: 0;
    width: 36px;
    height: 36px;
    position: relative;
  }
  .logo-diamond {
    position: absolute;
    inset: 8px;
    border: 2px solid var(--accent);
    transform: rotate(45deg);
    border-radius: 2px;
  }
  .logo-diamond-2 {
    inset: 14px;
    border-color: var(--silk);
    opacity: 0.6;
  }

  .chassis-title {
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
    font-weight: 700;
    letter-spacing: 0.35em;
    font-size: 22px;
    color: var(--silk);
    /* Drop the UA margin so the header chrome sits
       exactly where it did when this was a <div>. */
    margin: 0;
    line-height: 1.2;
  }
  .chassis-sub {
    font-size: 10px;
    letter-spacing: 0.25em;
    color: var(--silk-dim);
    margin-top: 2px;
  }
  .chassis-head-right {
    display: flex;
    align-items: center;
    gap: 20px;
  }
  .power {
    display: flex;
    gap: 16px;
  }
  .serial {
    font-size: 10px;
    letter-spacing: 0.2em;
    color: var(--silk-dim);
    padding: 4px 10px;
    border: 1px dashed var(--silk-dim);
    border-radius: 4px;
  }

  @media (max-width: 640px) {
    .chassis-head-right {
      flex-wrap: wrap;
      gap: 8px;
    }
    .serial {
      font-size: 9px;
      padding: 2px 6px;
      letter-spacing: 0.14em;
    }
    .chassis-title {
      font-size: 18px;
      letter-spacing: 0.25em;
    }
  }

  .chassis-main {
    display: block;
  }

  .chassis-foot {
    display: flex;
    justify-content: space-between;
    align-items: center;
    margin-top: 18px;
    padding: 8px 16px;
    font-size: 10px;
    letter-spacing: 0.18em;
    color: var(--silk-dim);
    border-top: 1px dashed rgba(255, 255, 255, 0.08);
  }
  .chassis-foot-mid b {
    color: var(--accent);
    letter-spacing: 0.24em;
  }
  .chain-link {
    color: inherit;
    text-decoration: none;
  }
  .chain-link:hover {
    color: var(--silk);
  }
  .chain-sep {
    opacity: 0.5;
  }

  .foot-service-btn {
    display: inline-flex;
    align-items: center;
    gap: 8px;
    background: transparent;
    border: 1px dashed var(--silk-dim);
    color: var(--silk-dim);
    padding: 5px 12px;
    border-radius: 4px;
    font-family: inherit;
    font-size: 10px;
    letter-spacing: 0.22em;
    cursor: pointer;
    transition: all 140ms ease;
  }
  .foot-service-btn:hover,
  .foot-service-btn.foot-service-on {
    color: var(--silk);
    border-style: solid;
    border-color: var(--accent);
    background: rgba(255, 255, 255, 0.03);
  }
  .foot-service-icon {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    width: 16px;
    height: 16px;
    border: 1px solid currentColor;
    border-radius: 3px;
    font-size: 11px;
  }
</style>

<script lang="ts">
  import Etch from '../primitives/Etch.svelte';
  import PanelButton from '../primitives/PanelButton.svelte';
  import Segmented from '../primitives/Segmented.svelte';
  import type { Machine } from './machine.svelte';

  let { machine }: { machine: Machine } = $props();
  const view = $derived(machine.view);

  const SPEEDS = [
    { label: '1 Hz', hz: 1 },
    { label: '10 Hz', hz: 10 },
    { label: '100 Hz', hz: 100 },
    { label: 'MAX', hz: 0 },
  ];

  const speed = $derived(SPEEDS.findIndex((s) => s.hz === machine.speed));
  const nextSpeed = (): void => machine.setSpeed(SPEEDS[(speed + 1) % SPEEDS.length]!.hz);

  const counters = $derived([
    { label: 'STEPS', value: view.steps },
    { label: 'READS', value: view.reads },
    { label: 'WRITES', value: view.writes },
  ]);
</script>

<div class="controls">
  <Etch>CONTROL</Etch>
  <div class="ctrl-grid">
    <PanelButton
      label="STEP BACK"
      sub="1 INSTR"
      onClick={machine.stepBack}
      disabled={!machine.canStepBack}
    />
    <PanelButton
      label="STEP"
      sub="1 INSTR"
      onClick={machine.step}
      disabled={view.halted || machine.running}
    />
    {#if machine.running}
      <PanelButton label="BREAK" sub="PAUSE" variant="red" onClick={machine.pause} />
    {:else}
      <PanelButton
        label="RUN"
        sub="CONTINUOUS"
        variant="green"
        onClick={machine.run}
        disabled={view.halted}
      />
    {/if}
    <div class="ctrl-next-speed">
      <PanelButton label={SPEEDS[speed]!.label} sub="SPEED" onClick={nextSpeed} />
    </div>
    <PanelButton label="RESET" sub="PC ← 00" variant="amber" onClick={machine.reset} />
  </div>

  <div class="ctrl-speed">
    <Etch inline={true}>SPEED</Etch>
    <div class="ctrl-speed-row">
      {#each SPEEDS as s (s.hz)}
        <button
          type="button"
          class={['speed-btn', { 'speed-on': machine.speed === s.hz }]}
          onclick={() => machine.setSpeed(s.hz)}
        >
          {s.label}
        </button>
      {/each}
    </div>
  </div>

  <div class="ctrl-counters">
    {#each counters as c (c.label)}
      <div class="ctr">
        <span class="ctr-k">{c.label}</span>
        <Segmented text={String(c.value).padStart(5, '0')} size="sm" dim={c.label !== 'STEPS'} />
      </div>
    {/each}
  </div>
</div>

<style>
  .controls {
    background: var(--chassis-2);
    border: 1px solid var(--chassis-edge);
    border-radius: 6px;
    padding: 8px 12px;
  }
  .ctrl-grid {
    display: grid;
    grid-template-columns: repeat(4, 1fr);
    gap: 6px;
    margin-top: 6px;
  }
  /* A phone has room for one button, and not for the row of speeds. */
  .ctrl-next-speed {
    display: none;
  }
  .ctrl-speed {
    margin-top: 8px;
    display: flex;
    align-items: center;
    gap: 10px;
  }
  .ctrl-speed-row {
    display: flex;
    gap: 4px;
    flex: 1;
  }
  .speed-btn {
    flex: 1;
    background: rgba(0, 0, 0, 0.3);
    border: 1px solid var(--chassis-edge);
    color: var(--silk-dim);
    font-family: inherit;
    font-size: 10px;
    letter-spacing: 0.16em;
    padding: 4px 6px;
    border-radius: 3px;
    cursor: pointer;
  }
  .speed-btn:hover {
    color: var(--silk);
  }
  .speed-btn.speed-on {
    background: var(--accent);
    color: #0a0806;
    border-color: var(--accent);
  }
  .ctrl-counters {
    display: flex;
    justify-content: space-between;
    margin-top: 8px;
    gap: 8px;
    flex-wrap: wrap;
  }
  .ctr {
    display: flex;
    flex-direction: column;
    gap: 2px;
    align-items: flex-start;
  }
  .ctr-k {
    font-size: 9px;
    letter-spacing: 0.2em;
    color: var(--silk-dim);
  }
</style>

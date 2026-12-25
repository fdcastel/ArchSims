<script lang="ts">
  import { tick } from 'svelte';
  import type { MemoryArrow } from './types';

  // Arrows between cells of the memory grid, each with its label above the grid.
  interface Props {
    /** Container whose bounds the SVG covers. Memory cells inside it must carry `data-addr`. */
    container: HTMLElement | null;
    arrows: MemoryArrow[];
    /** First address on screen; the arrows are redrawn when it changes. */
    pageStart?: number;
  }

  let { container, arrows, pageStart = 0 }: Props = $props();

  interface Drawn {
    path: string;
    color: string;
    label: string;
    x: number;
    width: number;
  }

  let drawn = $state.raw<Drawn[]>([]);
  let labelY = $state(0);
  let resizeTick = $state(0);

  const LABEL_GAP = 6;

  function draw(box: HTMLElement): Drawn[] {
    const bounds = box.getBoundingClientRect();
    const center = (address: number): { x: number; y: number } | null => {
      const cell = box.querySelector(`[data-addr="${address}"]`)?.getBoundingClientRect();
      if (!cell) return null; // on another page
      return {
        x: cell.left - bounds.left + cell.width / 2,
        y: cell.top - bounds.top + cell.height / 2,
      };
    };

    const result: Drawn[] = [];
    for (const { from, to, label, color = 'var(--accent)', otherSide = false } of arrows) {
      const start = center(from);
      const end = center(to);
      if (!start || !end) continue;
      // A curve shows better than a straight line across the grid.
      const dx = end.x - start.x;
      const dy = end.y - start.y;
      const length = Math.hypot(dx, dy) || 1;
      const bend = Math.min(40, length / 3) * (otherSide ? -1 : 1);
      const x = (start.x + end.x) / 2 - (dy / length) * bend;
      const y = (start.y + end.y) / 2 + (dx / length) * bend;
      result.push({
        path: `M ${start.x} ${start.y} Q ${x} ${y} ${end.x} ${end.y}`,
        color,
        label,
        x,
        width: label.length * 6.7 + 10,
      });
    }

    // Each label goes above the middle of its arrow, or as near as the others allow.
    result.sort((a, b) => a.x - b.x);
    let left = 4;
    for (const arrow of result) {
      arrow.x = Math.max(arrow.x, left + arrow.width / 2);
      left = arrow.x + arrow.width / 2 + LABEL_GAP;
    }
    let right = bounds.width - 4;
    for (const arrow of [...result].reverse()) {
      arrow.x = Math.min(arrow.x, right - arrow.width / 2);
      right = arrow.x - arrow.width / 2 - LABEL_GAP;
    }
    // Between the header and the grid, where they hide neither bytes nor the legend.
    labelY = box.querySelector('.mem-grid')!.getBoundingClientRect().top - bounds.top - 9;
    return result;
  }

  $effect(() => {
    void arrows;
    void pageStart;
    void resizeTick;
    void tick().then(() => {
      drawn = container ? draw(container) : [];
    });
  });

  $effect(() => {
    if (!container) return;
    const observer = new ResizeObserver(() => (resizeTick += 1));
    observer.observe(container);
    return () => observer.disconnect();
  });
</script>

<svg
  class={['amo', { visible: drawn.length > 0 }]}
  aria-hidden="true"
  xmlns="http://www.w3.org/2000/svg"
>
  {#each drawn as { path, color, label, x, width }, i (i)}
    <g style:color>
      <marker
        id={`amo-head-${i}`}
        viewBox="0 0 10 10"
        refX="9"
        refY="5"
        markerWidth="6"
        markerHeight="6"
        orient="auto"
      >
        <path d="M 0 0 L 10 5 L 0 10 z" fill="currentColor" />
      </marker>
      <path
        class="amo-line"
        d={path}
        fill="none"
        stroke="currentColor"
        stroke-width="2"
        stroke-dasharray="4 3"
        marker-end={`url(#amo-head-${i})`}
        opacity="0.9"
      />
      <g transform={`translate(${x}, ${labelY})`}>
        <rect x={-width / 2} y="-7" {width} height="14" rx="3" class="amo-label-bg" />
        <text x="0" y="1" text-anchor="middle" dominant-baseline="middle" class="amo-label">
          {label}
        </text>
      </g>
    </g>
  {/each}
</svg>

<style>
  .amo {
    position: absolute;
    inset: 0;
    width: 100%;
    height: 100%;
    pointer-events: none;
    z-index: 3;
    opacity: 0;
    transition: opacity 180ms ease;
  }
  .amo.visible {
    opacity: 1;
  }

  .amo-label {
    fill: var(--silk);
    font-size: 9px;
    letter-spacing: 0.14em;
    font-family: 'IBM Plex Mono', ui-monospace, Menlo, Consolas, monospace;
  }
  .amo-label-bg {
    fill: rgba(20, 18, 16, 0.85);
    stroke: currentColor;
    stroke-width: 1;
  }

  @media (prefers-reduced-motion: reduce) {
    .amo {
      transition: none;
    }
  }
</style>

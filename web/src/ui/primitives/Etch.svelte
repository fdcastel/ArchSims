<script lang="ts">
  interface Props {
    inline?: boolean;
    children?: import('svelte').Snippet;
  }
  let { inline = false, children }: Props = $props();
</script>

<div class={['etch', { 'etch-inline': inline }]}>
  {@render children?.()}
</div>

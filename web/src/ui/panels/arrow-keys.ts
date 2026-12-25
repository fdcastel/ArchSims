const MOVES: Record<string, (index: number, columns: number, last: number) => number> = {
  ArrowUp: (i, columns) => i - columns,
  ArrowDown: (i, columns) => i + columns,
  ArrowLeft: (i) => i - 1,
  ArrowRight: (i) => i + 1,
  Home: () => 0,
  End: (_, __, last) => last,
};

/**
 * Keys for a list or grid of breakpoint buttons, which is one Tab stop: arrows,
 * Home and End move the focus, Enter and Space call `toggle`. The container
 * needs `data-arrow-keys`.
 */
export function handleArrowKeys(event: KeyboardEvent, toggle: () => void, columns = 1): void {
  if (event.key === 'Enter' || event.key === ' ') {
    event.preventDefault(); // Space would scroll the page
    toggle();
    return;
  }
  const move = MOVES[event.key];
  const button = event.currentTarget as HTMLElement;
  const buttons = [
    ...(button.closest('[data-arrow-keys]')?.querySelectorAll<HTMLElement>('[role="button"]') ??
      []),
  ];
  if (!move || event.ctrlKey || event.altKey || event.metaKey) return;
  event.preventDefault();
  buttons[move(buttons.indexOf(button), columns, buttons.length - 1)]?.focus();
}

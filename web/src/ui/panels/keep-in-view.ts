/** Scrolls the `data-scrolls` box that a row is in, and not the page, until its neighbours show too. */
export function keepInView(row: HTMLElement): void {
  const list = row.closest('[data-scrolls]')!;
  const view = list.getBoundingClientRect();
  const { top, bottom, height } = row.getBoundingClientRect();
  if (top - height < view.top) list.scrollTop += top - height - view.top;
  else if (bottom + height > view.bottom) list.scrollTop += bottom + height - view.bottom;
}

import { tv } from 'tailwind-variants';

export const buttonCls = tv({
  base: 'relative appearance-none focus:outline-hidden focus-visible:ring-3 focus-visible:ring-accent-10 has-focus-visible:z-10 has-focus-visible:ring-3 has-focus-visible:ring-accent-10 has-disabled:cursor-not-allowed',
  variants: {
    display: {
      none: ' ',
      button:
        'inline-flex items-center justify-center gap-1 uppercase font-medium',
      compact:
        'inline-flex items-center justify-center gap-1 whitespace-nowrap',
      listItem:
        'flex w-full items-center px-2.5 py-2 text-left hover:bg-accent-3 active:bg-accent-5',
    },
    variant: {
      none: ' ',
      primary:
        'shadow-sm border border-transparent bg-accent-9 hover:bg-accent-10 active:bg-accent-10 text-accent-0 ' +
        'disabled:bg-neutral-3 disabled:text-neutral-11 has-disabled:bg-neutral-3 has-disabled:text-neutral-11',
      outline:
        'shadow-sm bg-accent-2 hover:bg-accent-3 active:bg-accent-5 text-accent-12 border border-accent-6 hover:border-accent-7 ' +
        'disabled:bg-neutral-2 disabled:text-neutral-9 disabled:border-neutral-5 has-disabled:bg-neutral-2 has-disabled:text-neutral-9 has-disabled:border-neutral-5',
      danger:
        'shadow-sm bg-danger-7 hover:bg-danger-8 active:bg-danger-8 text-white border border-transparent focus-visible:ring-danger-8 has-focus-visible:ring-danger-8 ' +
        'disabled:bg-neutral-2 disabled:text-neutral-9 disabled:border-neutral-5 has-disabled:bg-neutral-2 has-disabled:text-neutral-9 has-disabled:border-neutral-5',
      success:
        'shadow-sm bg-green-9 hover:bg-green-10 active:bg-green-10 text-white border border-transparent focus-visible:ring-green-8 has-focus-visible:ring-green-8 ' +
        'disabled:bg-neutral-2 disabled:text-neutral-9 disabled:border-neutral-5 has-disabled:bg-neutral-2 has-disabled:text-neutral-9 has-disabled:border-neutral-5',
      outlineDark: 'shadow-sm bg-neutral-12 text-neutral-0',
      facet:
        'shadow-sm border border-accent-5 bg-accent-2/50 text-accent-12 hover:bg-accent-3 disabled:opacity-50 ' +
        'aria-pressed:border-accent-8 aria-pressed:bg-accent-5 aria-pressed:text-accent-12 aria-pressed:font-medium aria-pressed:hover:bg-accent-5 ' +
        'has-checked:border-accent-8 has-checked:bg-accent-5 has-checked:text-accent-12 has-checked:font-medium has-checked:hover:bg-accent-5',
    },
    size: {
      none: ' ',
      icon: 'size-8 rounded-xl [&_svg]:size-4',
      iconLg: 'px-2 py-1 rounded-xl [&_svg]:size-6',
      xs: 'px-1.5 py-1 text-xs rounded-xl tracking-tight [&_svg]:size-3',
      sm: 'px-2 py-1.5 text-xs rounded-xl tracking-tight [&_svg]:size-3',
      md: 'px-3 py-2 text-sm rounded-xl [&_svg]:size-4',
      lg: 'px-4 py-3 text-base rounded-xl [&_svg]:size-5',
    },
  },
  defaultVariants: {
    display: 'button',
    variant: 'primary',
    size: 'md',
  },
});

export const inputCls = tv({
  base: [
    'block w-full rounded-md sm:text-sm',
    'bg-accent-2 border-accent-7 text-accent-12 placeholder:text-accent-7',
    'disabled:bg-neutral-2 disabled:border-neutral-7 disabled:text-neutral-11 disabled:placeholder:text-neutral-9',
    'read-only:bg-neutral-2 read-only:border-neutral-7 read-only:text-neutral-11 read-only:placeholder:text-neutral-9',
    'focus:outline-hidden focus:ring-accent-7 focus:border-accent-8',
  ],
});

export const inputGroupCls = tv({
  base: [
    'isolate flex rounded-md shadow-xs',
    '*:-ml-px *:rounded-none *:shadow-none [&>*:first-child]:ml-0 [&>*:first-child]:rounded-l-md [&>*:last-child]:rounded-r-md',
    '[&>*:focus]:z-10 [&>*:focus-within]:z-10',
  ],
});

export const cardCls = tv({
  base: 'group bg-neutral-1 relative border border-neutral-6 shadow-xs rounded-sm sm:rounded-lg p-3 mb-1',
});

export const buttonGroupCls = tv({
  base: 'inline-flex',
  variants: {
    layout: {
      joined:
        'isolate rounded-xl shadow-sm *:-ml-px *:first:ml-0 *:rounded-none *:shadow-none *:first:rounded-l-xl *:last:rounded-r-xl [&>*:focus-visible]:z-10',
      wrap: 'flex-wrap gap-1',
    },
  },
  defaultVariants: { layout: 'joined' },
});

export const badgeCls = tv({
  base: 'inline-flex items-center rounded-full px-2 py-0.5 text-xs',
  variants: {
    variant: {
      neutral:
        'border border-neutral-7 bg-neutral-2 font-medium tracking-wide text-neutral-11',
      accent: 'bg-accent-3 tracking-tight text-accent-11',
    },
  },
  defaultVariants: { variant: 'neutral' },
});

export const checkboxInputCls = tv({
  base: 'size-4 rounded-sm border-2 border-accent-9 bg-accent-2 text-accent-10 checked:border-transparent checked:bg-accent-10 focus:ring-accent-9',
});

export const typographyCls = tv({
  base: 'tracking-tight',
  variants: {
    variant: {
      heading: 'text-3xl text-accent-12 drop-shadow-sm tracking-wide',
      smallHeading: 'text-xl md:text-2xl text-neutral-12 drop-shadow-sm tracking-wide',
      cardHeading: 'text-lg font-bold text-accent-12',
      section: 'text-3xl text-accent-11 drop-shadow-sm tracking-wide',
      label: 'block text-sm text-neutral-11 mt-1',
    },
    spacing: {
      default: '',
      topLevel: 'mt-8',
    },
  },
  defaultVariants: {
    variant: 'heading',
    spacing: 'default',
  },
});

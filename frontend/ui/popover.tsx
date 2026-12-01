'use client';

import * as React from 'react';
import * as PopoverPrimitive from '@radix-ui/react-popover';
import { cn } from '@/lib/cn';
import { X } from 'lucide-react';

export const Popover = PopoverPrimitive.Root;

export const PopoverTrigger = PopoverPrimitive.Trigger;

export const PopoverAnchor = PopoverPrimitive.Anchor;

function PopoverPortal({
  children,
  className,
  ...props
}: PopoverPrimitive.PopoverPortalProps & { className?: string }) {
  return (
    <PopoverPrimitive.Portal {...props}>
      <div
        className={cn(
          'fixed inset-0 z-40 flex items-start justify-center sm:items-center',
          className,
        )}
      >
        {children}
      </div>
    </PopoverPrimitive.Portal>
  );
}
PopoverPortal.displayName = PopoverPrimitive.Portal.displayName;

export const PopoverContent = React.forwardRef<
  React.ComponentRef<typeof PopoverPrimitive.Content>,
  React.ComponentPropsWithoutRef<typeof PopoverPrimitive.Content> & {
    portalClassName?: string;
    showClose?: boolean;
  }
>(function PopoverContent(
  { className, portalClassName, children, showClose = true, ...props },
  ref,
) {
  return (
    <PopoverPortal className={portalClassName}>
      <PopoverPrimitive.Content
        ref={ref}
        className={cn(
          'z-30 data-[side=top]:animate-slideUpAndFade data-[side=bottom]:animate-slideDownAndFade',
          'border border-neutral-7 bg-neutral-1 text-neutral-12 p-3 shadow-lg',
          'sm:max-w-lg rounded-lg overflow-y-auto max-h-full',
          className,
        )}
        {...props}
      >
        {/* <PopoverPrimitive.Arrow className="fill-current text-white" /> */}
        {children}
        {showClose && (
          <PopoverPrimitive.Close className="absolute right-3 top-3 rounded-xs opacity-70 ring-offset-neutral-7 transition-opacity hover:opacity-100 focus:outline-hidden focus:ring-2 focus:ring-accent-7 focus:ring-offset-2 disabled:pointer-events-none data-[state=open]:bg-accent-5 data-[state=open]:text-white">
            <X className="size-4" />
            <span className="sr-only">Zavřít</span>
          </PopoverPrimitive.Close>
        )}
      </PopoverPrimitive.Content>
    </PopoverPortal>
  );
});
PopoverContent.displayName = PopoverPrimitive.Content.displayName;

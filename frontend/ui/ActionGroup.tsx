'use client';

import React, { Suspense, useRef, useState } from 'react';
import { Dialog, DialogContent } from '@/ui/dialog';
import { Spinner } from '@/ui/Spinner';
import {
  DropdownMenu,
  DropdownMenuButton,
  DropdownMenuContent,
  DropdownMenuLink,
  DropdownMenuTrigger,
} from '@/ui/dropdown';
import { useConfirm } from '@/ui/Confirm';
import type { ResolvedAction } from '@/lib/actions';
import { buttonCls } from '@/ui/style';
import { cn } from '@/lib/cn';
import { ChevronDown, Plus } from 'lucide-react';
import Link from 'next/link';

type BucketKey = 'add' | 'more';

const toArray = <T,>(v: T | readonly T[] | undefined): readonly T[] => {
  if (v === undefined) return [];
  return Array.isArray(v) ? v : ([v] as readonly T[]);
};

function partitionActions<Id extends string>(
  actions: readonly ResolvedAction<Id>[],
  {
    primary,
    groups,
    variant,
  }: {
    primary?: Id | readonly Id[];
    groups?: Partial<Record<'add', readonly Id[]>>;
    variant: 'toolbar' | 'row';
  },
): {
  primary: readonly ResolvedAction<Id>[];
  buckets: {
    key: BucketKey;
    items: readonly ResolvedAction<Id>[];
  }[];
} {
  const menuActions = actions.filter((a) => !a.primaryOnly);
  if (variant === 'row') {
    return {
      primary: [],
      buckets:
        menuActions.length > 0 ? [{ key: 'more' as const, items: menuActions }] : [],
    };
  }

  const explicitPrimary = toArray(primary);
  const primarySet = new Set<Id>(
    explicitPrimary.length > 0
      ? explicitPrimary
      : actions.filter((x) => x.group === 'primary').map((x) => x.id),
  );
  const declaredGroups: Partial<Record<BucketKey, readonly Id[]>> = groups ?? {
    add: actions.filter((x) => x.group === 'add').map((x) => x.id),
  };

  const claimed = new Set<Id>(primarySet);
  const buckets: { key: BucketKey; items: ResolvedAction<Id>[] }[] = [];

  for (const [key, ids] of Object.entries(declaredGroups) as ['add', readonly Id[]][]) {
    const idSet = new Set(ids);
    const items = menuActions.filter((a) => !claimed.has(a.id) && idSet.has(a.id));
    for (const a of items) claimed.add(a.id);
    if (items.length > 0) buckets.push({ key, items });
  }

  const remaining = menuActions.filter((a) => !claimed.has(a.id));
  if (remaining.length > 0) buckets.push({ key: 'more', items: remaining });

  return {
    primary:
      explicitPrimary.length > 0
        ? [...primarySet].flatMap((id) => actions.filter((a) => a.id === id))
        : actions.filter((a) => primarySet.has(a.id)),
    buckets,
  };
}

export function ActionGroup<Id extends string = string>({
  className,
  actions,
  primary,
  groups,
  variant = 'toolbar',
  align,
  iconOnly = false,
}: {
  className?: string;
  actions: readonly ResolvedAction<Id>[] | undefined;
  primary?: Id | readonly Id[];
  groups?: Partial<Record<'add', readonly Id[]>>;
  variant?: 'toolbar' | 'row';
  align?: 'start' | 'end';
  iconOnly?: boolean;
}) {
  const confirm = useConfirm();
  const [dialogAction, setDialogAction] = useState<Extract<
    ResolvedAction<Id>,
    { render: () => React.ReactNode }
  > | null>(null);
  const [pending, setPending] = useState<string | null>(null);
  const openingDialogFromDropdown = useRef(false);

  if (!actions?.length) return null;

  const { primary: primaryActions, buckets } = partitionActions(actions, {
    primary,
    groups,
    variant,
  });

  const fire = async (
    action: ResolvedAction<Id>,
    { fromDropdown = false }: { fromDropdown?: boolean } = {},
  ) => {
    if ('render' in action) {
      openingDialogFromDropdown.current = fromDropdown;
      requestAnimationFrame(() => setDialogAction(action));
      return;
    }
    if (!('execute' in action)) return;
    if (action.confirm) {
      try {
        const options =
          typeof action.confirm === 'string'
            ? { description: action.confirm }
            : action.confirm;
        await confirm(options);
      } catch {
        return;
      }
    }
    setPending(action.key);
    try {
      await action.execute();
    } finally {
      setPending(null);
    }
  };

  return (
    <div
      className={cn('inline-flex items-stretch gap-2', className)}
      onClick={(e) => {
        if (e.currentTarget.contains(e.target as Node)) e.stopPropagation();
      }}
    >
      {primaryActions.map((a) =>
        'href' in a ? (
          <Link
            key={a.key}
            href={a.href}
            download={a.download}
            prefetch={a.download ? false : undefined}
            className={buttonCls({
              variant: a.variant ?? 'outline',
              size: 'sm',
              className:
                a.primaryContent != null
                  ? 'p-0 overflow-hidden hover:brightness-90'
                  : undefined,
            })}
          >
            {a.primaryContent ?? (
              <>
                {a.icon && <a.icon className="size-4" />}
                <span className={iconOnly && a.icon ? 'sr-only' : undefined}>
                  {a.label}
                </span>
              </>
            )}
          </Link>
        ) : (
          <button
            key={a.key}
            type="button"
            disabled={pending === a.key}
            className={buttonCls({
              variant: a.variant ?? 'outline',
              size: 'sm',
              className:
                a.primaryContent != null
                  ? 'p-0 overflow-hidden hover:brightness-90'
                  : undefined,
            })}
            onClick={() => fire(a)}
          >
            {a.primaryContent ?? (
              <>
                {a.icon && <a.icon className="size-4" />}
                <span className={iconOnly && a.icon ? 'sr-only' : undefined}>
                  {a.label}
                </span>
              </>
            )}
          </button>
        ),
      )}
      {buckets.map(({ key, items }) => (
        <DropdownMenu key={key}>
          {variant === 'row' ? (
            <DropdownMenuTrigger.RowDots className="relative top-0 right-0" />
          ) : key === 'add' ? (
            <DropdownMenuTrigger
              className={buttonCls({ variant: 'outline', size: 'sm' })}
            >
              <Plus className="size-5" />
              &thinsp;
              <ChevronDown className="size-5" />
            </DropdownMenuTrigger>
          ) : (
            <DropdownMenuTrigger.CornerDots className="relative top-0 right-0" />
          )}

          <DropdownMenuContent
            align={align ?? (variant === 'toolbar' ? 'end' : 'start')}
            onCloseAutoFocus={(event) => {
              if (!openingDialogFromDropdown.current) return;
              openingDialogFromDropdown.current = false;
              event.preventDefault();
            }}
          >
            {items.map((a) =>
              'href' in a ? (
                <DropdownMenuLink
                  key={a.key}
                  href={a.href}
                  download={a.download}
                  prefetch={a.download ? false : undefined}
                  className={
                    a.variant === 'danger'
                      ? 'bg-danger-3/70 text-danger-11 data-highlighted:bg-danger-9'
                      : undefined
                  }
                >
                  {a.icon && <a.icon className="size-4" />}
                  {a.label}
                </DropdownMenuLink>
              ) : (
                <DropdownMenuButton
                  key={a.key}
                  disabled={pending === a.key}
                  onSelect={() => fire(a, { fromDropdown: true })}
                  className={
                    a.variant === 'danger'
                      ? 'bg-danger-3/70 text-danger-11 data-highlighted:bg-danger-9'
                      : undefined
                  }
                >
                  {a.icon && <a.icon className="size-4" />}
                  {a.label}
                </DropdownMenuButton>
              ),
            )}
          </DropdownMenuContent>
        </DropdownMenu>
      ))}

      {dialogAction && (
        <Dialog
          open
          modal={dialogAction.modal}
          onOpenChange={() => setDialogAction(null)}
        >
          <DialogContent {...dialogAction.dialogProps}>
            <Suspense fallback={<Spinner />}>{dialogAction.render()}</Suspense>
          </DialogContent>
        </Dialog>
      )}
    </div>
  );
}

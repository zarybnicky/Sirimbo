'use client';

import React from 'react';
import { typographyCls } from '@/ui/style';
import Link, { LinkProps } from 'next/link';
import { ArrowLeft, ChevronRight } from 'lucide-react';
import { ActionGroup } from '@/ui/ActionGroup';
import { ResolvedAction } from '@/lib/actions';

type PageHeaderProps<Id extends string = string> = {
  variant?: NonNullable<Parameters<typeof typographyCls>[0]>['variant'];
  actions?: ResolvedAction<Id>[];
  primary?: Id | readonly Id[];
  groups?: Record<'add', Id[]>;
  breadcrumbs?: { title: string; href: LinkProps['href'] }[];
  title: React.ReactNode;
  breadcrumbLabel?: string;
  subtitle?: React.ReactNode;
  image?: React.ReactNode;
  children?: React.ReactNode;
};

export function PageHeader<Id extends string = string>({
  breadcrumbs,
  title,
  breadcrumbLabel = typeof title === 'string' ? title : undefined,
  subtitle,
  image,
  actions,
  primary,
  groups,
  children,
  variant = 'heading',
}: PageHeaderProps<Id>) {
  const parent = breadcrumbs?.at(-1);

  return (
    <div className="@container/header my-4 min-w-0">
      <div className="flex flex-wrap-reverse items-center justify-between gap-x-3 gap-y-2 [&:has(>nav)>[data-page-title]]:basis-full">
        {breadcrumbs && parent?.href && (
          <nav className="min-w-0 flex-1 text-sm text-neutral-11">
            <Link
              href={parent.href}
              className="flex items-center gap-1.5 lg:hidden wrap-anywhere underline decoration-current/50 hover:decoration-current hover:text-neutral-12"
            >
              <ArrowLeft aria-hidden className="size-3.5 shrink-0" />
              <span className="truncate" title={parent.title}>
                {parent.title}
              </span>
            </Link>

            <ol className="hidden lg:flex flex-wrap items-baseline gap-1.5 wrap-anywhere">
              {breadcrumbs.map((crumb, i) => (
                <li
                  key={i}
                  className="inline-flex min-w-0 max-w-64 items-baseline gap-1.5"
                >
                  {i > 0 && (
                    <ChevronRight
                      aria-hidden
                      className="size-3 shrink-0 self-center text-neutral-9"
                    />
                  )}
                  <Link
                    href={crumb.href}
                    className="truncate text-neutral-11 underline decoration-current/50 hover:decoration-current hover:text-neutral-12"
                    title={crumb.title}
                  >
                    {crumb.title}
                  </Link>
                </li>
              ))}
              <li className="inline-flex min-w-0 max-w-64 items-baseline gap-1.5">
                <ChevronRight
                  aria-hidden
                  className="size-3 shrink-0 self-center text-neutral-9"
                />
                <span aria-current="page" className="truncate" title={breadcrumbLabel}>
                  {breadcrumbLabel}
                </span>
              </li>
            </ol>
          </nav>
        )}

        <div
          data-page-title
          className="order-first grid min-w-0 max-w-full grid-cols-[minmax(0,1fr)] gap-y-2 has-[[data-header-image]:not(:empty)]:basis-full has-[[data-header-image]:not(:empty)]:grid-cols-[minmax(0,1fr)_auto] gap-x-3 @min-[28rem]/header:gap-x-5"
        >
          <h1
            className={typographyCls({
              variant,
              spacing: 'default',
              className:
                'col-start-1 col-span-full min-w-0 max-w-full wrap-anywhere my-0! @min-[28rem]/header:col-span-1',
            })}
          >
            {title}
          </h1>
          {subtitle && (
            <div className="col-start-1 min-w-0 text-sm text-accent-12 wrap-anywhere">
              {subtitle}
            </div>
          )}
          {image && (
            <div
              data-header-image
              className="empty:hidden pr-1 pb-1 col-start-2 row-start-2 self-start justify-self-end @min-[28rem]/header:row-start-1 @min-[28rem]/header:row-span-2"
            >
              {image}
            </div>
          )}
        </div>

        {(!!actions?.length || children) && (
          <div className="ml-auto flex max-w-full flex-wrap items-center justify-end gap-2">
            {!!actions?.length && (
              <ActionGroup
                className="max-w-full flex-wrap justify-end"
                primary={primary}
                groups={groups}
                actions={actions}
              />
            )}
            {children}
          </div>
        )}
      </div>
    </div>
  );
}

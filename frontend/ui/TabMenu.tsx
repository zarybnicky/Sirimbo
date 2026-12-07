'use client';

import { useAuth } from '@/lib/auth';
import type { AccessRequirements } from '@/lib/auth-claims';
import { cn } from '@/lib/cn';
import Link from 'next/link';
import { useSearchParams } from 'next/navigation';
import React from 'react';

export interface TabProps extends AccessRequirements {
  id: string;
  title: React.ReactNode;
  children: React.ReactNode;
}

export function Tab({ children }: TabProps) {
  return children;
}

function collectTabs(children: React.ReactNode): TabProps[] {
  return React.Children.toArray(children).flatMap((child) => {
    if (!React.isValidElement<TabProps>(child)) return [];
    if (child.type === React.Fragment) return collectTabs(child.props.children);
    return child.type === Tab ? [child.props] : [];
  });
}

export type TabMenuProps = {
  className?: string;
  children?: React.ReactNode;
} & (
  | { queryParam: string; selected?: never; onSelect?: never }
  | { queryParam?: never; selected: string | null | undefined; onSelect: (id: string) => void }
);

export function TabMenu({
  className,
  children,
  selected,
  queryParam,
  onSelect,
}: TabMenuProps) {
  const { canAccess } = useAuth();
  const search = useSearchParams();
  const selectedId = queryParam === undefined ? selected : search?.get(queryParam);
  const tabs = collectTabs(children).filter(canAccess);
  const active = tabs.find((tab) => tab.id === selectedId) ?? tabs[0];
  if (!active) return null;

  return (
    <>
      {tabs.length > 1 && (
        <nav
          className={cn(
            'print:hidden border-b border-neutral-7 mb-2 flex space-x-4 max-w-full overflow-y-auto',
            className,
          )}
        >
          {tabs.map((tab) => {
            const isActive = tab.id === active.id;
            const props = {
              'aria-current': isActive ? ('page' as const) : undefined,
              className: cn(
                'whitespace-nowrap py-2 px-1 border-b-2 font-medium text-sm inline-flex gap-1',
                isActive
                  ? 'border-accent-9 text-accent-11'
                  : 'border-transparent text-neutral-11 hover:text-neutral-12 hover:border-neutral-8',
              ),
            };
            return queryParam === undefined ? (
              <button
                key={tab.id}
                type="button"
                onClick={() => onSelect(tab.id)}
                {...props}
              >
                {tab.title}
              </button>
            ) : (
              <TabLink
                key={tab.id}
                search={search?.toString()}
                name={queryParam}
                value={tab.id}
                {...props}
              >
                {tab.title}
              </TabLink>
            );
          })}
        </nav>
      )}

      <React.Fragment key={active.id}>{active.children}</React.Fragment>
    </>
  );
}

function TabLink({
  search,
  name,
  value,
  ...props
}: { search?: string; name: string; value: string } & Pick<
  React.ComponentProps<typeof Link>,
  'aria-current' | 'className' | 'children'
>) {
  const params = new URLSearchParams(search);
  params.set(name, value);

  return <Link href={`?${params}`} scroll={false} prefetch={false} {...props} />;
}

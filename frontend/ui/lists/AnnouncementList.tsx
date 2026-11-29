import { ListItem, useListHref } from '@/ui/ListItem';
import { ComboboxButton } from '@/ui/fields/Combobox';
import { TextField } from '@/ui/fields/text';
import { useAuth } from '@/lib/auth';
import { AnnouncementsDocument, type AnnouncementStatus } from '@/graphql/Announcement';
import { numericDateWithYearFormatter, numericFullFormatter } from '@/ui/format';
import { AnnouncementAudienceBadges } from '@/ui/AnnouncementAudienceBadges';
import { STATUS_LABEL } from '@/ui/AnnouncementShared';
import { buttonCls } from '@/ui/style';
import { SubmitButton } from '@/ui/submit';
import { Pin, Plus } from 'lucide-react';
import Link from 'next/link';
import { useParams, usePathname } from 'next/navigation';
import { parseAsString, parseAsStringLiteral, useQueryStates } from 'nuqs';
import React from 'react';
import { useQuery } from 'urql';
import { useFuzzySearch } from '@/lib/useFuzzySearch';
import { AnnouncementSortControls, type SortOption } from '@/ui/Announcements';
import { AnnouncementsOrderBy } from '@/graphql';
import { DotSeparated } from '../DotSeparated';

const trainerStatuses = [
  { id: null, label: 'Všechny' },
  { id: 'DRAFT', label: 'Koncepty' },
  { id: 'SCHEDULED', label: 'Naplánované' },
  { id: 'PUBLISHED', label: 'Aktuální' },
  { id: 'ARCHIVED', label: 'Archiv' },
] satisfies { id: AnnouncementStatus | null; label: string }[];
const memberStatuses = trainerStatuses.filter(({ id }) => id !== 'DRAFT' && id !== 'SCHEDULED');

export function AnnouncementList() {
  const currentId = useParams<{ id?: string }>()?.id;
  const pathname = usePathname() ?? '';
  const addHref = useListHref('/nastenka/add');
  const auth = useAuth();
  const [{ listSearch: search, sort, status: statusFilter }, setFilters] = useQueryStates(
    {
      listSearch: parseAsString.withDefault('').withOptions({ history: 'replace' }),
      sort: parseAsStringLiteral<SortOption>(['created', 'updated']).withDefault('created'),
      status: parseAsStringLiteral(trainerStatuses.map(({ id }) => id ?? 'all')).withDefault('PUBLISHED'),
    },
    { history: 'push' },
  );
  const statuses = auth.canCreateAnnouncement ? trainerStatuses : memberStatuses;
  const status = statusFilter === 'all'
    ? null
    : statuses.find(({ id }) => id === statusFilter)?.id ?? 'PUBLISHED';
  const orderBy = sort === 'created' ? 'CREATED_AT_DESC' : 'UPDATED_AT_DESC';

  return (
    <div className="flex flex-col h-full">
      <div className="px-1 my-2 flex gap-2 items-center justify-between flex-wrap">
        <div className="font-bold first-letter:uppercase flex-1">Nástěnka</div>

        {auth.canCreateAnnouncement && (
          <Link
            href={addHref}
            className={buttonCls({
              size: 'icon',
              variant: pathname.endsWith('/add') ? 'primary' : 'outline',
            })}
          >
            <Plus />
          </Link>
        )}
        <ComboboxButton
          value={status}
          placeholder="Všechny stavy"
          options={statuses}
          searchable={false}
          onChange={(value) => setFilters({ status: statuses.find(({ id }) => id === value)?.id ?? 'all' })}
        />
        <AnnouncementSortControls
          sort={sort}
          onChange={(sort) => setFilters({ sort })}
        />

        <TextField
          type="search"
          className="w-full"
          placeholder="Vyhledat..."
          value={search}
          onChange={(e) => setFilters({ listSearch: e.currentTarget.value })}
        />
      </div>

      <AnnouncementListPages
        key={`${status}:${sort}`}
        currentId={currentId}
        search={search}
        status={status}
        orderBy={orderBy}
      />
    </div>
  );
}

interface AnnouncementListPagesProps {
  search: string;
  currentId?: string;
  status: AnnouncementStatus | null;
  orderBy: AnnouncementsOrderBy;
}

function AnnouncementListPages(props: AnnouncementListPagesProps) {
  const [pages, setPages] = React.useState<(string | undefined)[]>([undefined]);
  const handleLoadMore = React.useCallback((endCursor: string) => {
    setPages((xs) => [...xs, endCursor]);
  }, []);

  return (
    <div className="grow h-full overflow-y-auto scrollbar">
      {pages.map((cursor, index) => (
        <AnnouncementListPage
          {...props}
          key={cursor ?? 'first'}
          cursor={cursor}
          onLoadMore={index === pages.length - 1 ? handleLoadMore : undefined}
        />
      ))}
    </div>
  );
}

function AnnouncementListPage({
  cursor,
  search,
  currentId,
  status,
  orderBy,
  onLoadMore,
}: AnnouncementListPagesProps & {
  cursor?: string;
  onLoadMore?: (endCursor: string) => void;
}) {
  const [{ data, error, fetching }] = useQuery({
    query: AnnouncementsDocument,
    variables: { first: 50, cursor, orderBy, condition: status ? { status } : undefined },
  });

  const pageInfo = data?.announcements?.pageInfo;
  const items = useFuzzySearch(data?.announcements?.nodes ?? [], ['id', 'title'], search);

  if (!data && fetching) {
    return <div className="p-4 text-center">Načítám...</div>;
  }
  if (error) {
    return <p className="p-4 text-sm text-neutral-11">Příspěvky se nepodařilo načíst.</p>;
  }
  if (!cursor && data?.announcements?.totalCount === 0) {
    return <p className="p-4 text-sm text-neutral-11">Žádné příspěvky.</p>;
  }

  return (
    <>
      {items.map((item) => (
        <ListItem
          key={item.id}
          href={`/nastenka/${item.id}`}
          selected={currentId === item.id}
          wrap
          title={
            <div className="flex flex-wrap items-center gap-2 font-medium">
              {item.isSticky && (
                <span title="Stálý příspěvek">
                  <Pin className="size-3.5 rotate-45" />
                </span>
              )}
              <span>{item.title}</span>
            </div>
          }
          subtitle={
            <div className="flex flex-wrap justify-between items-baseline gap-4 text-xs">
              <DotSeparated>
                {item.authorName && <div>{item.authorName}</div>}
                <time
                  dateTime={item.createdAt}
                  title={numericFullFormatter.format(new Date(item.createdAt))}
                >
                  {numericDateWithYearFormatter.format(new Date(item.createdAt))}
                </time>
                {item.updatedAt !== null && (
                  <time
                    dateTime={item.updatedAt}
                    title={numericFullFormatter.format(new Date(item.updatedAt))}
                  >
                    Upraveno
                  </time>
                )}
                {STATUS_LABEL[item.status]}
              </DotSeparated>
              <AnnouncementAudienceBadges audiences={item.announcementAudiences.nodes} />
            </div>
          }
        />
      ))}
      {pageInfo?.hasNextPage && pageInfo.endCursor && onLoadMore && (
        <div className="p-2 flex justify-center">
          <SubmitButton
            type="button"
            disabled={fetching}
            onClick={() => onLoadMore(pageInfo.endCursor)}
          >
            Načíst starší...
          </SubmitButton>
        </div>
      )}
    </>
  );
}

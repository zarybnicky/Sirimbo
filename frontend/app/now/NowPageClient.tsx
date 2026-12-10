'use client';

import { formatDisciplines } from '@/lib/disciplines';
import { RadioGroup } from '@/ui/fields/RadioGroupField.tsx';
import { EventListDocument, type EventListQuery } from '@/graphql/Event';
import { compareText } from '@/lib/compare';
import {
  formatEventName,
  formatEventType,
  formatStartsIn,
  shortTimeFormatter,
} from '@/ui/format';
import { addDays, startOfDay } from 'date-fns';
import { parseAsStringLiteral, useQueryState } from 'nuqs';
import React from 'react';
import { useQuery } from 'urql';

type EnrichedEvent = {
  event: NonNullable<EventListQuery['eventsList']>[number];
  since: Date;
  until: Date;
};

type GroupingBucket = {
  key: string;
  label: string;
  current: EnrichedEvent[];
  upcoming: EnrichedEvent[];
};

type GroupingMode = 'location' | 'trainer';

const groupingOptions = [
  { id: 'location', label: 'Podle míst' },
  { id: 'trainer', label: 'Podle trenérů' },
] satisfies { id: GroupingMode; label: string }[];

function gatherBuckets(
  data: EventListQuery | undefined,
  now: Date,
  mode: GroupingMode,
): GroupingBucket[] {
  const buckets = new Map<string, GroupingBucket>();

  for (const event of data?.eventsList ?? []) {
    const { eventTrainersList, location, locationText } = event;
    const groups =
      mode === 'trainer'
        ? [
            ...eventTrainersList.map((x) => ({
              key: x.personId,
              label: x.person?.name ?? 'Neznámý trenér',
            })),
            ...(eventTrainersList.length === 0
              ? [{ key: 'trainer:none', label: 'Bez trenéra' }]
              : []),
          ]
        : [
            {
              key: location
                ? `id:${location.id}`
                : locationText
                  ? `txt:${locationText}`
                  : 'none',
              label: location?.name ?? locationText ?? '',
            },
          ];

    for (const group of groups) {
      if (!buckets.has(group.key)) {
        buckets.set(group.key, { ...group, current: [], upcoming: [] });
      }
      const bucket = buckets.get(group.key)!;

      const since = new Date(event.since);
      const until = new Date(event.until);
      if (since <= now && until > now) {
        bucket.current.push({ event, since, until });
      } else if (since > now) {
        bucket.upcoming.push({ event, since, until });
      }
    }
  }

  return [...buckets.values()]
    .filter((bucket) => bucket.current.length > 0 || bucket.upcoming.length > 0)
    .toSorted((a, b) => compareText(a.label, b.label));
}

export default function NowPage() {
  const [reference, setReference] = React.useState(() => new Date());
  React.useEffect(() => {
    const intervalId = setInterval(() => setReference(new Date()), 1000);
    return () => clearInterval(intervalId);
  }, []);

  const [grouping, setGrouping] = useQueryState(
    'grouping',
    parseAsStringLiteral(groupingOptions.map(({ id }) => id))
      .withDefault('location')
      .withOptions({ history: 'push' }),
  );

  const [{ data, fetching, error }] = useQuery({
    query: EventListDocument,
    variables: {
      condition: {
        isVisible: true,
        isCancelled: false,
        overlaps: {
          start: startOfDay(reference).toISOString(),
          end: startOfDay(addDays(reference, 2)).toISOString(),
        },
      },
      orderBy: ['SINCE_ASC'],
    },
  });
  const buckets = React.useMemo(
    () => gatherBuckets(data, reference, grouping),
    [data, reference, grouping],
  );

  return (
    <>
      <header className="flex justify-between items-baseline gap-1 mb-4">
        <h1 className="text-3xl font-semibold tracking-tight">Právě probíhá</h1>
        <RadioGroup
          name="now-grouping"
          value={grouping}
          options={groupingOptions}
          onValueChange={(x) => setGrouping(x as GroupingMode)}
        />
      </header>

      {error ? (
        <div>Nepodařilo se načíst data. Zkuste stránku obnovit.</div>
      ) : fetching && !data ? (
        <div>Načítám…</div>
      ) : buckets.length === 0 ? (
        <div>Žádné události během dalších dvou dní</div>
      ) : (
        <div className="grid gap-6 lg:grid-cols-2">
          {buckets.map((bucket) => (
            <section key={bucket.key} className="flex flex-col gap-2">
              <h2 className="text-2xl font-semibold">{bucket.label}</h2>

              {bucket.current.length > 0 && (
                <h4 className="text-sm font-medium uppercase tracking-wide text-neutral-9 border-b border-accent-6 pb-2">
                  Probíhá
                </h4>
              )}
              {bucket.current.map(({ since, until, event }) => (
                <article key={event.id} className="border border-accent-7">
                  <p className="mt-2 text-lg text-accent-10">
                    {shortTimeFormatter.formatRange(since, until)}
                  </p>
                  <p className="text-sm uppercase tracking-wide text-accent-11">
                    {[formatEventType(event.type), formatDisciplines(event.disciplines)]
                      .filter(Boolean)
                      .join(' ')}
                  </p>
                  <h3 className="mt-1 text-2xl font-semibold text-accent-12">
                    {formatEventName(event)}
                  </h3>
                  {grouping === 'location' && event.eventTrainersList.length > 0 && (
                    <p className="mt-2 text-sm text-accent-9">
                      {event.eventTrainersList
                        .flatMap((x) => x.person?.name ?? [])
                        .join(', ')}
                    </p>
                  )}
                </article>
              ))}

              {bucket.upcoming.length > 0 && (
                <h4 className="text-sm font-medium uppercase tracking-wide text-neutral-9 border-b border-accent-6 pb-2">
                  Nadcházející
                </h4>
              )}
              {bucket.upcoming.map(({ since, until, event }) => (
                <article key={event.id}>
                  <p className="text-sm uppercase tracking-wide text-accent-11">
                    {[formatEventType(event.type), formatDisciplines(event.disciplines)]
                      .filter(Boolean)
                      .join(' ')}
                  </p>
                  <span className="text-sm text-neutral-9">
                    {shortTimeFormatter.formatRange(since, until)} (
                    {formatStartsIn(reference, since)})
                  </span>
                  {grouping === 'location' && event.eventTrainersList.length > 0 && (
                    <p className="text-xs text-neutral-9">
                      {event.eventTrainersList
                        .flatMap((x) => x.person?.name ?? [])
                        .join(', ')}
                    </p>
                  )}
                </article>
              ))}
            </section>
          ))}
        </div>
      )}
    </>
  );
}

'use client';

import { formatDisciplines } from '@/lib/disciplines';
import { DotSeparated } from '@/ui/DotSeparated';

import {
  EventSeriesDocument,
  type EventSeriesQuery,
  UpdateEventSeriesDocument,
} from '@/graphql/Event';
import { useAuth } from '@/lib/auth';
import { useActions } from '@/lib/actions';
import { eventActions } from '@/lib/actions/event';
import { ActionGroup } from '@/ui/ActionGroup';
import { cn } from '@/lib/cn';
import { isTruthy } from '@/lib/truthyFilter';
import { PageHeader } from '@/ui/PageHeader';
import { EditableText } from '@/ui/EditableText';
import { FormError } from '@/ui/form';
import {
  formatEventSeriesType,
  formatEventType,
  numericDateWithYearFormatter,
  shortTimeFormatter,
} from '@/ui/format';
import { EntityLink } from '@/ui/EntityLink';
import Link from 'next/link';
import React from 'react';
import { useQuery } from 'urql';
import { AttendanceStatsLink } from '@/ui/EventAttendance.tsx';

type SeriesEvent = NonNullable<EventSeriesQuery['eventSeries']>['eventsList'][number];
type Detail = {
  name: string;
  key: string;
  label: string;
  href?: string;
  missing?: string;
} | null;

function eventDetails(event: SeriesEvent): Detail[] {
  const time = shortTimeFormatter.formatRange(
    new Date(event.since),
    new Date(event.until),
  );
  const trainers = event.eventTrainersList
    .map((x) => x.person?.name)
    .filter(Boolean)
    .join(', ');
  const trainerKey = event.eventTrainersList
    .map((x) => x.personId)
    .toSorted()
    .join(',');
  const cohorts = event.targetCohortsList
    .flatMap((x) => (x.cohort ? [x.cohort] : []))
    .toSorted((a, b) => a.id.localeCompare(b.id));

  return [
    { name: 'Čas', key: time, label: time },
    event.disciplines.length > 0
      ? {
          name: 'Disciplína',
          key: event.disciplines.join(','),
          label: formatDisciplines(event.disciplines),
          missing: '',
        }
      : null,
    event.type
      ? { name: 'Typ', key: event.type, label: formatEventType(event.type) }
      : null,
    event.location
      ? {
          name: 'Místo konání',
          key: `location:${event.location.id}`,
          label: event.location.name,
          href: `/lokality/${event.location.id}`,
          missing: 'Místo neurčeno',
        }
      : event.locationText
        ? {
            name: 'Místo konání',
            key: `text:${event.locationText}`,
            label: event.locationText,
            missing: 'Místo neurčeno',
          }
        : null,
    trainers
      ? { name: 'Trenéři', key: trainerKey, label: trainers, missing: 'Bez trenéra' }
      : null,
    cohorts.length > 0
      ? {
          name: 'Skupiny',
          key: cohorts.map((x) => x.id).join(','),
          label: cohorts.map((x) => x.name).join(', '),
          missing: 'Bez skupiny',
        }
      : null,
  ];
}

function majority(values: Detail[]) {
  const counts = new Map<string, number>();
  for (const value of values) {
    if (value) counts.set(value.key, (counts.get(value.key) ?? 0) + 1);
  }
  return values.find((x) => x && (counts.get(x.key) ?? 0) > values.length / 2) ?? null;
}

export function EventSeries({
  initialSeries,
}: Readonly<{
  initialSeries: NonNullable<EventSeriesQuery['eventSeries']>;
}>) {
  const [{ data, error }] = useQuery({
    query: EventSeriesDocument,
    variables: { id: initialSeries.id },
  });
  const series = data?.eventSeries ?? initialSeries;
  const auth = useAuth();
  const rows = series.eventsList.map(eventDetails);
  const common =
    rows[0]?.map((_, i) => majority(rows.map((row) => row[i] ?? null))) ?? [];

  return (
    <>
      <PageHeader
        title={
          <EditableText
            mutation={UpdateEventSeriesDocument}
            id={series.id}
            field="name"
            value={series.name}
            placeholder="(Bez názvu)"
            trim
            editable={
              auth.isAdmin ||
              series.eventsList.some((event) => auth.canManageEvent(event))
            }
          />
        }
        breadcrumbLabel={formatEventSeriesType(series.eventsList)}
        breadcrumbs={[{ title: 'Události', href: '/akce' }]}
      />
      <dl className="mb-4 text-sm tabular">
        {common.filter(isTruthy).map((detail) => (
          <React.Fragment key={detail.key}>
            <dt>{detail.name}</dt>
            <dd>
              {detail.href ? (
                <Link className="underline" href={detail.href}>
                  {detail.label}
                </Link>
              ) : (
                detail.label
              )}
            </dd>
          </React.Fragment>
        ))}
      </dl>

      <FormError error={error} />
      {series.eventsList.length === 0 ? (
        <p>Série nemá žádné termíny.</p>
      ) : (
        <div className="grid grid-cols-[auto_max-content_minmax(0,1fr)_auto] divide-y divide-neutral-4 overflow-hidden rounded-lg border border-neutral-4 bg-neutral-1">
          {series.eventsList.map((event, i) => (
            <EventRow
              key={event.id}
              event={event}
              details={rows[i]!}
              seriesName={series.name}
              common={common}
            />
          ))}
        </div>
      )}
    </>
  );
}

function EventRow({
  event,
  details,
  seriesName,
  common,
}: Readonly<{
  event: SeriesEvent;
  details: Detail[];
  seriesName: string | null;
  common: Detail[];
}>) {
  const auth = useAuth();
  const actions = useActions(eventActions, event);
  const name = event.name?.trim();
  const displayName = name === seriesName?.trim() ? null : name;
  const inlineDetails = details.flatMap((detail, i) => {
    if (detail?.key === common[i]?.key) return [];
    if (detail) return [detail];
    const missing = common[i]?.missing;
    return missing
      ? [{ name: common[i]!.name, key: `missing:${i}`, label: missing }]
      : [];
  });

  return (
    <div className="col-span-full grid grid-cols-subgrid items-center gap-x-2 gap-y-1 px-3 py-2 text-sm lg:gap-x-4">
      <ActionGroup className="col-start-1 row-start-1" variant="row" actions={actions} />
      <EntityLink
        type="event"
        entity={event}
        tab="registrations"
        className={cn(
          'col-start-2 row-start-1 text-right font-medium leading-5 tabular-nums text-neutral-12 underline',
          event.isCancelled && 'text-neutral-10',
        )}
      >
        {numericDateWithYearFormatter.formatRange(
          new Date(event.since),
          new Date(event.until),
        )}
      </EntityLink>
      <DotSeparated
        className={cn(
          'col-start-3 row-start-1 min-w-0 text-neutral-11',
          event.isCancelled && 'line-through text-neutral-10',
        )}
      >
        {displayName && (
          <span className="font-medium text-neutral-12">{displayName}</span>
        )}
        {inlineDetails.map((detail) => (
          <span key={detail.key}>
            {detail.href ? (
              <Link className="underline" href={detail.href}>
                {detail.label}
              </Link>
            ) : (
              detail.label
            )}
          </span>
        ))}
      </DotSeparated>

      {auth.canManageEvent(event) &&
        (!event.isCancelled ||
          event.stats.attended > 0 ||
          event.stats.notExcused > 0) && (
          <div className="col-start-4 row-start-1">
            <AttendanceStatsLink eventId={event.id} stats={event.stats} />
          </div>
        )}
    </div>
  );
}

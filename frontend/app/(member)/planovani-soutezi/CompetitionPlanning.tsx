'use client';

import {
  parseAsArrayOf,
  parseAsBoolean,
  parseAsInteger,
  parseAsString,
  parseAsStringLiteral,
  useQueryStates,
} from 'nuqs';
import { useAtom } from 'jotai';
import { atomWithStorage } from 'jotai/utils';
import { useQuery } from 'urql';
import type { CompetitionParticipantCondition } from '@/graphql';
import { CohortListDocument } from '@/graphql/Cohorts';
import { CoupleListDocument } from '@/graphql/Memberships';
import { PersonOptionsDocument } from '@/graphql/Person';
import { FacetFilter } from '@/ui/FacetFilter';
import { FormError } from '@/ui/form';
import { EventMap, type MapView } from '@/ui/EventMap';
import { DotSeparated } from '@/ui/DotSeparated';
import {
  CompetitionSuggestionEventsDocument,
  CompetitionSuggestionsDocument,
} from '@/graphql/CompetitionParticipation';
import { usePaginatedQuery } from '@/lib/usePaginatedQuery';
import { Popover, PopoverContent, PopoverTrigger } from '@/ui/popover';
import { Pagination } from '@/ui/Pagination';
import { compareCategories, formatCategoryName } from '@/ui/csts';
import { compareText } from '@/lib/compare';
import { formatCount, formatDateOnlyRange } from '@/ui/format';
import { buttonCls, cardCls } from '@/ui/style';
import { ChevronLeft } from 'lucide-react';
import * as Collapsible from '@radix-ui/react-collapsible';
import Link from 'next/link';
import * as React from 'react';
import { CompetitionLink } from '@/ui/Competitions';

const showMapAtom = atomWithStorage('competitionPlanningShowMap', true);

export function CompetitionPlanning() {
  const [since] = React.useState(() => new Date().toISOString().slice(0, 10));
  const [showMap, setShowMap] = useAtom(showMapAtom);
  const [filters, setFilters] = useQueryStates(
    {
      personIds: parseAsArrayOf(parseAsString).withDefault([]),
      coupleId: parseAsString,
      cohortIds: parseAsArrayOf(parseAsString).withDefault([]),
      registered: parseAsBoolean.withDefault(false),
      shape: parseAsStringLiteral<MapView>(['czechia', 'europe', 'world']),
      page: parseAsInteger,
    },
    { shallow: true, scroll: false },
  );
  const [people] = useQuery({ query: PersonOptionsDocument });
  const [couples] = useQuery({ query: CoupleListDocument });
  const [cohorts] = useQuery({ query: CohortListDocument });
  const competitor: CompetitionParticipantCondition = {
    personIds: filters.personIds.length > 0 ? filters.personIds : null,
    coupleId: filters.coupleId,
    cohortIds: filters.cohortIds.length > 0 ? filters.cohortIds : null,
  };

  const { data, fetching, error, pagination } = usePaginatedQuery({
    query: CompetitionSuggestionEventsDocument,
    variables: (offset) => ({
      competitor,
      since,
      offset,
      registeredOnly: filters.registered,
    }),
    limit: 50,
    getTotal: (data) => data.federationEvents?.totalCount,
  });
  const events = data?.federationEvents?.nodes ?? [];
  const [matchQuery] = useQuery({
    query: CompetitionSuggestionsDocument,
    variables: {
      ...competitor,
      since,
      eventIds: events.map((event) => event.id),
      registeredOnly: filters.registered,
    },
    pause: fetching || !!error || events.length === 0,
  });

  const matches = (matchQuery.data?.competitionSuggestionsList ?? []).flatMap((row) => {
    const competitor = row.couple ?? row.person;
    if (!row.competition || !competitor) return [];
    return {
      competition: row.competition,
      status: row.status,
      name: competitor.name,
      href: `/${row.couple ? 'pary' : 'clenove'}/${competitor.id}`,
    };
  });
  const byEvent = Map.groupBy(matches, (match) => match.competition.eventId);
  const plannedEvents = events.map((event) => {
    const eventMatches = byEvent.get(event.id) ?? [];
    const competitors = new Map<string, (typeof matches)[number]>();
    const competitions = new Map<
      string,
      {
        competition: (typeof matches)[number]['competition'];
        competitors: typeof matches;
      }
    >();
    for (const match of eventMatches) {
      if (!competitors.has(match.href) || match.status === 'registered') {
        competitors.set(match.href, match);
      }
      const group = competitions.get(match.competition.id);
      if (group) group.competitors.push(match);
      else
        competitions.set(match.competition.id, {
          competition: match.competition,
          competitors: [match],
        });
    }
    return {
      event,
      matchCount: eventMatches.length,
      competitors: [...competitors.values()],
      competitions: [...competitions.values()].toSorted((a, b) =>
        compareCategories(a.competition.category, b.competition.category),
      ),
    };
  });
  const summaries = new Map(plannedEvents.map((summary) => [summary.event.id, summary]));
  const hasCoordinates = events.some((x) => x.venueLat !== null && x.venueLng !== null);

  return (
    <>
      <div className="flex flex-wrap items-center gap-2 my-1">
        <FacetFilter
          label="Skupiny"
          value={filters.cohortIds}
          onChange={(cohortIds) =>
            void setFilters({ cohortIds, page: null }, { history: 'push' })
          }
          options={(cohorts.data?.cohortsList ?? []).map((x) => ({
            value: x.id,
            label: x.name,
          }))}
        />
        <FacetFilter
          label="Páry"
          value={filters.coupleId ? [filters.coupleId] : []}
          onChange={(ids) =>
            void setFilters(
              { coupleId: ids.at(-1) ?? null, page: null },
              { history: 'push' },
            )
          }
          options={(couples.data?.couplesList ?? []).map((x) => ({
            value: x.id,
            label: x.name,
          }))}
        />
        <FacetFilter
          label="Osoby"
          value={filters.personIds}
          onChange={(personIds) =>
            void setFilters({ personIds, page: null }, { history: 'push' })
          }
          options={(people.data?.people?.nodes ?? []).map((x) => ({
            value: x.id,
            label: x.name,
          }))}
        />
        <button
          type="button"
          aria-pressed={filters.registered}
          className={buttonCls({ display: 'compact', variant: 'facet', size: 'sm' })}
          onClick={() =>
            setFilters(
              { registered: !filters.registered, page: null },
              { history: 'push' },
            )
          }
        >
          Již přihlášení
        </button>
        {hasCoordinates && (
          <button
            type="button"
            aria-pressed={showMap}
            className={buttonCls({ display: 'compact', variant: 'facet', size: 'sm' })}
            onClick={() => setShowMap((x) => !x)}
          >
            Mapa
          </button>
        )}
        <p className="ml-auto whitespace-nowrap text-xs tabular-nums text-neutral-11">
          {fetching || (events.length > 0 && matchQuery.fetching)
            ? 'Načítám...'
            : pagination.total === 0
              ? '0 / 0'
              : `${(pagination.page - 1) * pagination.limit + 1}–${Math.min(pagination.page * pagination.limit, pagination.total)} / ${pagination.total}`}
        </p>
      </div>
      <FormError
        error={people.error ?? couples.error ?? cohorts.error ?? matchQuery.error}
      />
      {events.length === 0 && !fetching && (
        <p className="text-sm text-neutral-11">Nebyly nalezeny žádné možné soutěže.</p>
      )}
      <div className="space-y-1">
        {showMap && hasCoordinates && (
          <EventMap
            events={events}
            view={filters.shape ?? undefined}
            onViewChange={(shape) => setFilters({ shape }, { history: 'push' })}
            getEventWeight={(event) => summaries.get(event.id)?.matchCount ?? 0}
            renderEventDetails={(event) => {
              const summary = summaries.get(event.id);
              if (!summary) return null;
              return (
                <DotSeparated className="text-xs text-neutral-11">
                  {formatCount(summary.competitors.length, {
                    one: 'soutěžící',
                    few: 'soutěžící',
                    other: 'soutěžících',
                  })}
                  {formatCount(summary.competitions.length, {
                    one: 'soutěž',
                    few: 'soutěže',
                    other: 'soutěží',
                  })}
                </DotSeparated>
              );
            }}
          />
        )}
        {plannedEvents.map(({ event, competitors, competitions }) => (
          <Collapsible.Root key={event.id} className={cardCls()}>
            <div className="relative">
              <div className="pointer-events-none relative z-10 min-w-0 pr-11 [&_a]:pointer-events-auto [&_button]:pointer-events-auto">
                <CompetitionLink
                  className="font-semibold"
                  federation={event.federation}
                  eventId={event.externalId}
                >
                  {event.name}
                </CompetitionLink>

                <DotSeparated className="flex text-sm text-neutral-11">
                  {formatDateOnlyRange(event.startDate, event.endDate)}
                  {event.location || event.city}
                  <span className="font-medium text-accent-11">
                    {formatCount(competitions.length, {
                      one: 'soutěž',
                      few: 'soutěže',
                      other: 'soutěží',
                    })}
                  </span>
                  <EligibleCompetitors competitors={competitors} />
                </DotSeparated>
              </div>
              <Collapsible.Trigger className="absolute inset-0 flex w-full items-center justify-end rounded px-2 text-neutral-11 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-accent-8 [&[data-state=open]>svg]:-rotate-90">
                <ChevronLeft className="size-5 transition-transform" />
              </Collapsible.Trigger>
            </div>

            <Collapsible.Content className="mt-2 space-y-1 text-sm">
              {competitions.map(({ competition, competitors }) => (
                <div
                  key={competition.id}
                  className="flex items-baseline justify-between gap-3"
                >
                  <CompetitionLink
                    federation={competition.federation}
                    eventId={event.externalId}
                    competitionId={competition.externalId}
                  >
                    {formatCategoryName(competition)}
                  </CompetitionLink>
                  <EligibleCompetitors competitors={competitors} />
                </div>
              ))}
            </Collapsible.Content>
          </Collapsible.Root>
        ))}
      </div>
      <Pagination {...pagination} />
    </>
  );
}

function EligibleCompetitors({
  competitors,
}: {
  competitors: { name: string; href: string; status: string | null }[];
}) {
  if (competitors.length === 0) return null;
  const registered = competitors.filter((x) => x.status === 'registered').length;
  return (
    <Popover>
      <PopoverTrigger className="shrink-0 font-medium text-accent-11 underline decoration-dotted underline-offset-2">
        {competitors.length - registered > 0 &&
          formatCount(competitors.length - registered, {
            one: 'potenciální',
            few: 'potenciální',
            other: 'potenciálních',
          })}
        {registered > 0 && (
          <>
            {registered < competitors.length && ' · '}
            {formatCount(registered, {
              one: 'přihlášený',
              few: 'přihlášení',
              other: 'přihlášených',
            })}
          </>
        )}
      </PopoverTrigger>
      <PopoverContent
        align="start"
        className="max-h-80 overflow-y-auto text-sm space-y-1"
      >
        <h4 className="pr-6 font-semibold">Potenciální soutěžící</h4>
        {competitors
          .toSorted((a, b) => compareText(a.name, b.name))
          .map((competitor) => (
            <div
              key={competitor.href}
              className="flex items-baseline justify-between gap-3"
            >
              <Link
                href={competitor.href}
                prefetch={false}
                className="text-accent-11 underline"
              >
                {competitor.name}
              </Link>
              {(competitor.status === 'registered' ||
                competitor.status === 'cancelled') && (
                <span className="shrink-0 text-xs text-neutral-11">
                  {competitor.status === 'registered' ? 'Přihlášeno' : 'Odhlášeno'}
                </span>
              )}
            </div>
          ))}
      </PopoverContent>
    </Popover>
  );
}

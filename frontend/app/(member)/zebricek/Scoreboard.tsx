'use client';

import { DefinitionList } from '@/ui/DefinitionList';
import { useQuery } from 'urql';
import { PageHeader } from '@/ui/PageHeader';
import {
  getPeriodRange,
  periodOptions,
  PeriodPicker,
  type PeriodUnit,
} from '@/ui/PeriodPicker';
import { ScoreboardDocument } from '@/graphql/Scoreboard';
import { FacetRadioGroup } from '@/ui/FacetRadioGroup';
import { numberFormatter } from '@/ui/format';
import { buttonCls } from '@/ui/style';
import { Table } from '@/ui/Table';
import * as Tooltip from '@radix-ui/react-tooltip';
import { InfoIcon } from 'lucide-react';
import {
  parseAsIsoDateTime,
  parseAsString,
  parseAsStringEnum,
  useQueryStates,
} from 'nuqs';
import { EntityLink } from '@/ui/EntityLink';
import { useTenantConfig } from '@/lib/auth';

export function Scoreboard() {
  const { enableStarletImport } = useTenantConfig();
  const [filters, setFilters] = useQueryStates(
    {
      cohortId: parseAsString.withDefault(''),
      unit: parseAsStringEnum<PeriodUnit>(periodOptions.map((x) => x.value)).withDefault(
        'schoolyear',
      ),
      date: parseAsIsoDateTime,
    },
    { shallow: true, scroll: false },
  );
  const period = { unit: filters.unit, date: filters.date ?? new Date() };
  const range = getPeriodRange(period.unit, period.date);

  const [{ data, fetching, error }] = useQuery({
    query: ScoreboardDocument,
    variables: {
      cohortId: filters.cohortId || null,
      since: range?.since.toISOString().slice(0, 10),
      until: range?.until.toISOString().slice(0, 10),
    },
  });

  const cohorts = data?.cohortsList ?? [];
  const scoreboard = data?.scoreboardEntriesList ?? [];

  return (
    <>
      <PageHeader title="Žebříček aktivity">
        <Tooltip.Provider delayDuration={0}>
          <Tooltip.Root>
            <Tooltip.Trigger className={buttonCls({ variant: 'none', size: 'iconLg' })}>
              <InfoIcon />
            </Tooltip.Trigger>
            <Tooltip.Portal>
              <Tooltip.Content
                align="end"
                side="bottom"
                sideOffset={6}
                className="z-50 max-w-[min(32rem,calc(100vw-2rem))] rounded-lg border border-neutral-7 bg-neutral-1 p-3 text-neutral-12 shadow-lg"
              >
                <p className="mb-2 text-sm font-semibold">Skóre se skládá z:</p>
                <DefinitionList
                  items={{
                    'Individuální lekce': '1b, max. 4b/týden',
                    'Společné lekce': enableStarletImport
                      ? '1b; pro dny bez vyplněné docházky se počítají i vstupy (1b/den)'
                      : '1b',
                    Practice: '2b',
                    'Jednodenní klubová akce': '3b',
                    'Vícedenní klubová akce': '5b',
                    'Účast na soutěži': '2b za soutěžní den',
                    'Sportovní aktivita': <s>1b</s>,
                  }}
                />
              </Tooltip.Content>
            </Tooltip.Portal>
          </Tooltip.Root>
        </Tooltip.Provider>
      </PageHeader>

      <div className="min-w-0">
        <div className="mb-3 grid w-full grid-cols-1 gap-x-3 gap-y-2">
          <FacetRadioGroup
            inline
            name="scoreboard-cohort"
            label="Skupina"
            value={filters.cohortId}
            defaultValue=""
            onChange={(cohortId) => void setFilters({ cohortId })}
            options={[
              { value: '', label: 'Všechny skupiny' },
              ...cohorts.map((cohort) => ({ value: cohort.id, label: cohort.name })),
            ]}
          />
          <PeriodPicker
            name="scoreboard-period"
            value={period}
            onChange={({ unit, date }) => void setFilters({ unit, date })}
          />
        </div>

        <section>
          <Table
            busy={fetching}
            error={error}
            columns={[
              <span key="rank" className="sr-only">
                Pořadí
              </span>,
              'Člen',
              <span key="lessons" className="block text-center">
                Lekce
              </span>,
              <span key="groups" className="block text-center">
                Společné
              </span>,
              <span key="events" className="block text-center">
                Akce
              </span>,
              <span key="competitions" className="block text-center">
                Soutěže
              </span>,
              <span key="total" className="block text-center">
                Celkem
              </span>,
            ]}
            empty="Pro vybrané období nejsou žádné body."
          >
            {scoreboard.map((entry) => {
              const rank = Number(entry.ranking);
              return (
                <tr
                  key={`${entry.personId}-${entry.cohortId ?? 'all'}`}
                  className={
                    rank === 1
                      ? 'bg-[rgb(254,240,138)] text-black'
                      : rank === 2
                        ? 'bg-[rgb(186,230,253)] text-black'
                        : rank === 3
                          ? 'bg-[rgb(254,215,170)] text-black'
                          : ''
                  }
                >
                  <td className="font-bold">{numberFormatter.format(rank)}.</td>
                  <td>
                    {entry.person ? (
                      <EntityLink
                        type="person"
                        entity={entry.person}
                        className="font-medium text-inherit"
                      />
                    ) : (
                      '?'
                    )}
                  </td>
                  <td className="text-center">
                    {numberFormatter.format(BigInt(entry.lessonTotalScore))}
                  </td>
                  <td className="text-center">
                    {numberFormatter.format(BigInt(entry.groupTotalScore))}
                  </td>
                  <td className="text-center">
                    {numberFormatter.format(BigInt(entry.eventTotalScore))}
                  </td>
                  <td className="text-center">
                    {numberFormatter.format(BigInt(entry.competitionTotalScore))}
                  </td>
                  <td className="text-center font-bold">
                    {numberFormatter.format(BigInt(entry.totalScore))}
                  </td>
                </tr>
              );
            })}
          </Table>
        </section>
      </div>
    </>
  );
}

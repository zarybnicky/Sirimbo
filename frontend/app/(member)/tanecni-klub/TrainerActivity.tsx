'use client';

import { formatDisciplines } from '@/lib/disciplines';
import { useState } from 'react';
import { useAtom } from 'jotai';
import { atomWithStorage } from 'jotai/utils';
import { useQuery } from 'urql';
import { getPeriodRange, PeriodPicker, type PeriodValue } from '@/ui/PeriodPicker';
import { useActionMap } from '@/lib/actions';
import { tenantTrainerActions } from '@/lib/actions/tenantTrainer';
import { ActionRow } from '@/ui/ActionRow';
import { TrainerActivityDocument } from '@/graphql/Tenant';
import { EntityLink } from '@/ui/EntityLink';
import { badgeCls, buttonCls } from '@/ui/style';
import { moneyFormatter } from '@/ui/format';
import { useAuth } from '@/lib/auth';
import { cn } from '@/lib/cn.ts';

const showInactiveAtom = atomWithStorage('trainerActivityShowInactive', false);
const showAttendanceAtom = atomWithStorage('trainerActivityShowAttendance', false);

export function TrainerActivity() {
  const auth = useAuth();
  const [showInactive, setShowInactive] = useAtom(showInactiveAtom);
  const [showAttendance, setShowAttendance] = useAtom(showAttendanceAtom);
  const [period, setPeriod] = useState<PeriodValue>(() => ({
    unit: 'schoolyear',
    date: new Date(),
  }));
  const range = getPeriodRange(period.unit, period.date);

  const [{ data, error }] = useQuery({
    query: TrainerActivityDocument,
    variables: {
      start: range?.since.toISOString(),
      end: range?.until.toISOString(),
    },
  });
  const trainers = data?.tenant?.tenantTrainersList ?? [];
  const trainersByPerson = new Map(trainers.map((x) => [x.personId, x]));
  const rows = (data?.eventTrainerSummaryList ?? [])
    .flatMap((row) => {
      const person = row.attendance?.person;
      if (!person) return [];
      return {
        person,
        trainer: trainersByPerson.get(person.id)!,
        total: (row.groupCount ?? 0) + (row.lessonCount ?? 0),
        groupCount: row.groupCount ?? 0,
        lessonCount: row.lessonCount ?? 0,
        attendance: row.attendance,
      };
    })
    .toSorted((a, b) => b.total - a.total);
  const max = rows[0]?.total ?? 0;

  const trainerActionMap = useActionMap(tenantTrainerActions, trainers);
  return (
    <section className="@container/trainers my-3 min-w-0 space-y-1">
      <h2 className="text-lg font-bold">Trenéři</h2>
      <PeriodPicker value={period} onChange={setPeriod}>
        <button
          type="button"
          aria-pressed={showInactive}
          className={buttonCls({
            display: 'compact',
            variant: 'facet',
            size: 'sm',
            className: 'ml-3',
          })}
          onClick={() => setShowInactive((value) => !value)}
        >
          Zobrazit všechny
        </button>
        <button
          type="button"
          aria-pressed={showAttendance}
          className={buttonCls({ display: 'compact', variant: 'facet', size: 'sm' })}
          onClick={() => setShowAttendance((value) => !value)}
        >
          Zobrazit docházku
        </button>
      </PeriodPicker>
      {error && <p className="text-danger-11">{error.message}</p>}

      <div
        className={cn(
          'grid gap-y-2 @min-[40rem]/trainers:gap-x-6',
          showAttendance
            ? '@min-[40rem]/trainers:grid-cols-[max-content_minmax(0,1fr)_minmax(0,1fr)]'
            : '@min-[40rem]/trainers:grid-cols-[max-content_minmax(0,1fr)]',
        )}
      >
        <div className="hidden text-xs font-medium text-neutral-11 @min-[40rem]/trainers:col-start-2 @min-[40rem]/trainers:block">
          Společné / Lekce
        </div>
        {showAttendance && (
          <div className="hidden text-xs font-medium text-neutral-11 @min-[40rem]/trainers:col-start-3 @min-[40rem]/trainers:block">
            Docházka
          </div>
        )}
        {rows
          .filter((x) => showInactive || x.total > 0)
          .map(({ person, trainer, total, groupCount, lessonCount, attendance }) => (
            <div
              key={person.id}
              className="col-span-full grid grid-cols-1 items-center gap-1 text-sm @min-[40rem]/trainers:grid-cols-subgrid @min-[40rem]/trainers:gap-x-6"
            >
              <ActionRow
                className="min-w-0 mb-0"
                actions={trainer ? trainerActionMap.get(trainer.id) : undefined}
              >
                <span className="min-w-0">
                  <EntityLink type="person" entity={person} />
                  {trainer.disciplines.length > 0 && (
                    <span className="text-xs text-neutral-11 pl-1.5">
                      {formatDisciplines(trainer.disciplines)}
                    </span>
                  )}
                  {auth.isAdmin && (
                    <span className="block text-xs text-neutral-11 tabular-nums">
                      {moneyFormatter.format({
                        amount: trainer.memberPrice45MinAmount,
                        currency: trainer.currency,
                      }) || '-'}{' '}
                      {trainer.guestPrice45MinAmount
                        ? `(${moneyFormatter.format({ amount: trainer.guestPrice45MinAmount, currency: trainer.currency })})`
                        : ''}
                      {' / 45min'}
                    </span>
                  )}
                  {trainer.isExternal && <span className={badgeCls()}>Externí</span>}
                </span>
              </ActionRow>
              <div className="min-w-0">
                {total > 0 && (
                  <div
                    className="@container/activity relative h-5 text-xs tabular-nums"
                    style={{ width: `${(total / max) * 100}%` }}
                  >
                    <div className="flex h-full overflow-hidden rounded">
                      {groupCount > 0 && (
                        <span
                          className="min-w-0 shrink-0 overflow-hidden text-neutral-12"
                          style={{
                            width: `${(groupCount / total) * 100}%`,
                            backgroundColor: 'hsl(352, 70%, 75%)',
                          }}
                          title={`Společné: ${groupCount}`}
                        >
                          <span
                            className={cn(
                              'block truncate px-1 leading-5 tracking-tight',
                              groupCount && lessonCount
                                ? '@max-[6rem]/activity:invisible'
                                : '@max-[1.75rem]/activity:invisible',
                            )}
                          >
                            {groupCount}
                          </span>
                        </span>
                      )}
                      {lessonCount > 0 && (
                        <span
                          className="min-w-0 shrink-0 overflow-hidden text-neutral-12"
                          style={{
                            width: `${(lessonCount / total) * 100}%`,
                            backgroundColor: 'hsl(190, 70%, 68%)',
                          }}
                          title={`Lekce: ${lessonCount}`}
                        >
                          <span
                            className={cn(
                              'block truncate px-1 leading-5 tracking-tight',
                              groupCount && lessonCount
                                ? '@max-[6rem]/activity:invisible'
                                : '@max-[1.75rem]/activity:invisible',
                            )}
                          >
                            {lessonCount}
                          </span>
                        </span>
                      )}
                    </div>
                    <span
                      className={cn(
                        'absolute top-0 left-full ml-2 whitespace-nowrap leading-5',
                        groupCount && lessonCount
                          ? '@min-[6rem]/activity:hidden'
                          : '@min-[1.75rem]/activity:hidden',
                      )}
                    >
                      {groupCount} / {lessonCount}
                    </span>
                  </div>
                )}
              </div>
              {showAttendance && !!attendance?.totalEvents && (
                <div className="flex h-5 min-w-0 overflow-hidden rounded text-xs tabular-nums">
                  {[
                    {
                      count: attendance.unfilledEvents,
                      color: 'bg-danger-7 text-danger-12',
                      label: 'Chybí',
                    },
                    {
                      count: attendance.partiallyFilledEvents,
                      color: 'bg-danger-4 text-danger-12',
                      label: 'Částečně',
                    },
                    {
                      count: attendance.filledEvents,
                      color: 'bg-green-7 text-green-12',
                      label: 'Vyplněno',
                    },
                  ]
                    .filter((segment) => segment.count > 0)
                    .map((segment) => (
                      <span
                        key={segment.label}
                        className={`min-w-0 shrink-0 overflow-hidden ${segment.color}`}
                        style={{
                          width: `${(segment.count / attendance.totalEvents) * 100}%`,
                        }}
                      >
                        <span className="block truncate px-1 leading-5 tracking-tight">
                          {Math.round((segment.count / attendance.totalEvents) * 100)}%
                        </span>
                      </span>
                    ))}
                </div>
              )}
            </div>
          ))}
      </div>
    </section>
  );
}

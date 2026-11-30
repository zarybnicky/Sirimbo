'use client';

import { useState } from 'react';
import {
  addDays,
  eachDayOfInterval,
  endOfMonth,
  endOfWeek,
  format,
  isSameDay,
  isSameMonth,
  startOfDay,
  startOfMonth,
  startOfWeek,
} from 'date-fns';
import { useQuery } from 'urql';
import { EventDailySummaryDocument } from '@/graphql/Event';
import type { CalendarFilterInput } from '@/graphql';
import { PeriodNavigation } from '@/ui/PeriodPicker';

export function OverviewCalendar({
  initialMonth,
  filter,
  savedSearch,
}: {
  initialMonth: Date;
  filter?: CalendarFilterInput;
  savedSearch?: string;
}) {
  const [month, setMonth] = useState(() => startOfMonth(initialMonth));
  const [selected, setSelected] = useState(initialMonth);
  const since = startOfWeek(month, { weekStartsOn: 1 });
  const until = endOfWeek(endOfMonth(month), { weekStartsOn: 1 });
  const [{ data, error }] = useQuery({
    query: EventDailySummaryDocument,
    variables: {
      start: since.toISOString(),
      end: startOfDay(addDays(until, 1)).toISOString(),
      filter,
      savedSearch,
      timezone: Intl.DateTimeFormat().resolvedOptions().timeZone,
    },
  });
  const days = eachDayOfInterval({ start: since, end: until });
  const weeks = days
    .filter((_, index) => index % 7 === 0)
    .map((start, index) => {
      const first = format(start, 'yyyy-MM-dd');
      const last = format(addDays(start, 6), 'yyyy-MM-dd');
      const laneEnds: string[] = [];
      const spans = (data?.eventDailySummary?.spans ?? []).flatMap((span) => {
        if (span.startDate > last || span.endDate < first) return [];
        let lane = 0;
        if (span.eventType !== 'COMPETITION') {
          const available = laneEnds.findIndex((end) => end < span.startDate);
          lane = available === -1 ? laneEnds.length : available;
          laneEnds[lane] = span.endDate;
        }
        return [{ ...span, lane }];
      });
      const weekDays = days.slice(index * 7, index * 7 + 7).map((day) => {
        const date = format(day, 'yyyy-MM-dd');
        const continuing = spans.filter((x) => x.startDate <= date && x.endDate >= date);
        const competitions = continuing.filter((x) => x.eventType === 'COMPETITION');
        const events = continuing.filter((span) => span.eventType !== 'COMPETITION');
        const rows = data?.eventDailySummary?.days.filter((x) => x.day === date) ?? [];
        const dots = [
          ...rows.flatMap((row) =>
            Array.from(
              { length: row.eventType === 'COMPETITION' ? row.count : 1 },
              (_, index) => ({
                id: `${row.eventType}-${index}`,
                eventType: row.eventType,
              }),
            ),
          ),
          ...competitions.map((span) => ({ id: span.id, eventType: 'COMPETITION' })),
        ];
        const total = rows.reduce((sum, row) => sum + row.count, continuing.length);
        return { day, date, competitions, events, dots, total };
      });
      return {
        days: weekDays,
        lanes: laneEnds.length,
        spanTop:
          Math.max(
            1,
            Math.ceil(Math.max(...weekDays.map((day) => day.dots.length)) / 4),
          ) * 8,
      };
    });
  const today = new Date();
  return (
    <section className="w-72 max-w-full shrink-0 rounded border border-neutral-4 p-3">
      <div className="mb-3">
        <PeriodNavigation
          value={{ unit: 'month', date: month }}
          onChange={({ date }) => setMonth(startOfMonth(date))}
        />
      </div>
      {error && (
        <p role="alert" className="text-sm text-danger-11">
          {error.message}
        </p>
      )}
      <div className="grid grid-cols-7 text-center text-xs">
        {['Po', 'Út', 'St', 'Čt', 'Pá', 'So', 'Ne'].map((label) => (
          <span key={label} className="pb-2 text-neutral-11">
            {label}
          </span>
        ))}
        {weeks.flatMap((week) =>
          week.days.map(({ day, date, competitions, events, dots }) => {
            const spanTop = week.spanTop;
            return (
              <button
                key={day.toISOString()}
                type="button"
                onClick={() => {
                  setSelected(day);
                  setMonth(startOfMonth(day));
                }}
                className={`flex min-h-11 flex-col items-center justify-start gap-1 rounded hover:bg-neutral-5 ${isSameDay(day, selected) ? 'bg-accent-5' : ''} ${isSameMonth(day, month) ? 'text-neutral-12' : 'text-neutral-9'} ${isSameDay(day, today) ? 'font-bold underline' : ''}`}
              >
                <span className="pt-1">{day.getDate()}</span>
                <span
                  className="relative mb-1 w-full"
                  style={{ height: Math.max(6, spanTop + week.lanes * 8) }}
                >
                  {competitions.map((span) => (
                    <span
                      key={span.id}
                      className={`absolute top-0 h-1.5 bg-green-9/20 ${span.startDate === date ? 'rounded-l-full' : ''} ${span.endDate === date ? 'rounded-r-full' : ''}`}
                      style={{
                        left: span.startDate === date ? '50%' : 0,
                        right: span.endDate === date ? '50%' : 0,
                      }}
                    />
                  ))}
                  <span className="absolute inset-x-0 top-0 mx-auto flex max-w-8 flex-wrap justify-center gap-0.5">
                    {dots.map((dot) => (
                      <span
                        key={dot.id}
                        className="size-1.5 shrink-0 rounded-full"
                        style={{
                          backgroundColor:
                            dot.eventType === 'COMPETITION'
                              ? 'var(--color-green-9)'
                              : dot.eventType === 'GROUP'
                                ? 'hsl(352, 86%, 61%)'
                                : dot.eventType === 'LESSON'
                                  ? '#00B9DE'
                                  : 'var(--color-neutral-9)',
                        }}
                      />
                    ))}
                  </span>
                  {events.map((span) => (
                    <span
                      key={span.id}
                      className={`absolute h-1.5 bg-neutral-4 ${span.startDate === date ? 'rounded-l-full' : ''} ${span.endDate === date ? 'rounded-r-full' : ''}`}
                      style={{
                        top: spanTop + span.lane * 8,
                        left: span.startDate === date ? '25%' : 0,
                        right: span.endDate === date ? '25%' : 0,
                      }}
                    >
                      <span
                        style={{
                          left:
                            span.startDate === date
                              ? '33.333%'
                              : span.endDate === date
                                ? '66.667%'
                                : '50%',
                        }}
                        className="absolute size-1.5 -translate-x-1/2 rounded-full bg-neutral-9"
                      />
                    </span>
                  ))}
                </span>
              </button>
            );
          }),
        )}
      </div>
    </section>
  );
}

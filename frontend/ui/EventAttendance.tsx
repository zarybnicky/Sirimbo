import {
  type EventRegistrationAttendanceFragment,
  type EventWithTrainerFragment,
  UpdateAttendanceDocument,
} from '@/graphql/Event';
import * as React from 'react';
import { useMutation } from 'urql';
import type { AttendanceType } from '@/graphql';
import { Check, HelpCircle, type LucideIcon, X } from 'lucide-react';
import { useAsyncCallback } from 'react-async-hook';
import { FormError } from '@/ui/form';
import { buttonCls, buttonGroupCls } from '@/ui/style';
import Link from 'next/link';
import { cn } from '@/lib/cn.ts';
import { compareText } from '@/lib/compare.ts';

export const attendanceIcons: Record<AttendanceType, LucideIcon> = {
  ATTENDED: Check,
  UNKNOWN: HelpCircle,
  NOT_EXCUSED: X,
};

export function EventAttendance({
  attendance,
  canEdit,
}: Readonly<{
  attendance: EventRegistrationAttendanceFragment;
  canEdit: boolean;
}>) {
  const [result, update] = useMutation(UpdateAttendanceDocument);
  const setStatus = useAsyncCallback(async (status: AttendanceType) => {
    await update({
      input: {
        eirId: attendance.id,
        note: attendance.attendanceNote,
        status: attendance.status === status ? 'UNKNOWN' : status,
      },
    });
  });

  if (!attendance.status) return null;

  return (
    <div className="text-center flex flex-col justify-center items-center">
      {canEdit ? (
        <div className={buttonGroupCls()}>
          {(['ATTENDED', 'NOT_EXCUSED'] as const).map((status) => (
            <button
              key={status}
              type="button"
              onClick={() => setStatus.execute(status)}
              disabled={setStatus.loading}
              aria-pressed={attendance.status === status}
              className={buttonCls({
                display: 'compact',
                size: 'iconLg',
                variant:
                  attendance.status !== status
                    ? 'outline'
                    : status === 'ATTENDED'
                      ? 'success'
                      : 'danger',
              })}
            >
              {React.createElement(attendanceIcons[status], { strokeWidth: 1.5 })}
            </button>
          ))}
        </div>
      ) : (
        <span>
          {React.createElement(attendanceIcons[attendance.status], {
            className: 'mx-auto',
          })}
        </span>
      )}
      <FormError error={result.error} />
    </div>
  );
}
export function AttendanceStats({
  stats,
  className,
}: {
  stats: EventWithTrainerFragment['stats'];
  className?: string;
}) {
  return (
    <span
      className={cn(
        'inline-flex h-5 shrink-0 overflow-hidden rounded-lg border border-neutral-6 bg-neutral-1 text-[11px] font-medium leading-3 tabular-nums',
        className,
      )}
    >
      <span
        title="zúčastnilo se"
        className={cn(
          'inline-flex min-w-7 items-center justify-center gap-0.5 border-l border-neutral-6 px-1 first:border-l-0',
          'bg-green-3 text-green-11',
        )}
      >
        <Check className="size-3 shrink-0" />
        <span>{stats.attended}</span>
      </span>
      <span
        title="nezúčastnilo se"
        className={cn(
          'inline-flex min-w-7 items-center justify-center gap-0.5 border-l border-neutral-6 px-1 first:border-l-0',
          'bg-danger-3 text-danger-11',
        )}
      >
        <X className="size-3 shrink-0" />
        <span>{stats.notExcused}</span>
      </span>
      {stats.unknown > 0 && (
        <span
          title="nezadáno"
          className={cn(
            'inline-flex min-w-7 items-center justify-center gap-0.5 border-l border-neutral-6 px-1 first:border-l-0',
            'bg-neutral-2 text-neutral-11',
          )}
        >
          <HelpCircle className="size-3 shrink-0" aria-hidden />
          <span>{stats.unknown}</span>
        </span>
      )}
    </span>
  );
}

export function AttendanceStatsLink({
  eventId,
  stats,
  className,
}: {
  eventId: string;
  stats: EventWithTrainerFragment['stats'];
  className?: string;
}) {
  return (
    <Link
      href={`/termin/${eventId}?tab=registrations`}
      className={cn(
        'inline-flex shrink-0 rounded-lg shadow-sm hover:brightness-90 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-accent-8',
        className,
      )}
      onClick={(e) => e.stopPropagation()}
    >
      <AttendanceStats
        stats={stats}
        className="flex h-6 border-accent-7 hover:border-accent-9"
      />
    </Link>
  );
}

export function AttendanceSummary({
  eventId,
  items = [],
  compact,
  future,
}: {
  items:
    Pick<EventRegistrationAttendanceFragment, 'id' | 'status' | 'person'>[] | undefined;
  compact: boolean;
  future: boolean;
  eventId: string;
}) {
  if (compact) {
    return future ? null : (
      <AttendanceStatsLink
        eventId={eventId}
        stats={{
          total: items.length,
          attended: items.filter(({ status }) => status === 'ATTENDED').length,
          notExcused: items.filter(({ status }) => status === 'NOT_EXCUSED').length,
          unknown: items.filter(({ status }) => !status || status === 'UNKNOWN').length,
        }}
      />
    );
  }
  return (
    <div className="inline-flex flex-wrap items-center justify-end gap-3 text-sm">
      {items
        .filter(({ status }) => !future || (status !== null && status !== 'UNKNOWN'))
        .toSorted((a, b) => compareText(a.person?.name ?? '', b.person?.name ?? ''))
        .map(({ id, person, status }) => {
          const Icon = status ? attendanceIcons[status] : null;
          return (
            <span
              key={id}
              className="inline-flex items-center gap-1 whitespace-nowrap text-neutral-11"
            >
              {person?.firstName ?? person?.name}
              {Icon && <Icon className="size-4 shrink-0" />}
            </span>
          );
        })}
    </div>
  );
}

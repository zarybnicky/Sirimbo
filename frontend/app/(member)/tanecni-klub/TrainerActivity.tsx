import type { TenantQuery } from '@/graphql/Tenant';
import { EntityLink } from '@/ui/EntityLink';
import { badgeCls } from '@/ui/style';

export function TrainerActivity({ data }: { data: TenantQuery }) {
  const rows = (data.eventTrainerSummaryList ?? []).toSorted(
    (a, b) =>
      (b?.groupCount ?? 0) +
      (b?.lessonCount ?? 0) -
      (a?.groupCount ?? 0) -
      (a?.lessonCount ?? 0),
  );
  const max = Math.max(
    1,
    ...rows.map((row) => (row?.groupCount ?? 0) + (row?.lessonCount ?? 0)),
  );
  return (
    <div className="min-w-0 flex-1 space-y-3">
      {rows.map((row) => {
        const person = row?.attendance?.person;
        if (!row || !person) return null;
        const groups = row.groupCount ?? 0;
        const lessons = row.lessonCount ?? 0;
        const attendance = row.attendance!;
        const attendanceTotal = Math.max(
          1,
          attendance.filledEvents +
            attendance.partiallyFilledEvents +
            attendance.unfilledEvents,
        );
        const external = data.tenant?.tenantTrainersList.some(
          (trainer) => trainer.person?.id === person.id && trainer.isExternal,
        );
        return (
          <div
            key={person.id}
            className="grid grid-cols-[minmax(7rem,1fr)_minmax(0,2fr)] items-center gap-3 text-sm"
          >
            <div className="min-w-0">
              <EntityLink type="person" entity={person} />
              {external && (
                <span className={badgeCls({ className: 'ml-2' })}>Externí</span>
              )}
            </div>
            <div className="min-w-0 space-y-1">
              <div
                className="@container/activity relative h-5 text-xs tabular-nums"
                style={{ width: `${((groups + lessons) / max) * 100}%` }}
              >
                <div className="flex h-full overflow-hidden rounded">
                  {groups > 0 && (
                    <span
                      className="min-w-0 shrink-0 overflow-hidden text-neutral-12"
                      style={{
                        width: `${(groups / (groups + lessons)) * 100}%`,
                        backgroundColor: 'hsl(352, 86%, 61%)',
                      }}
                      title={`Skupiny: ${groups}`}
                    >
                      <span className="block truncate px-1 leading-5 @max-[6rem]/activity:invisible">
                        {groups}
                      </span>
                    </span>
                  )}
                  {lessons > 0 && (
                    <span
                      className="min-w-0 shrink-0 overflow-hidden text-neutral-12"
                      style={{
                        width: `${(lessons / (groups + lessons)) * 100}%`,
                        backgroundColor: '#00B9DE',
                      }}
                      title={`Lekce: ${lessons}`}
                    >
                      <span className="block truncate px-1 leading-5 @max-[6rem]/activity:invisible">
                        {lessons}
                      </span>
                    </span>
                  )}
                </div>
                <span
                  className="absolute top-0 left-full ml-2 whitespace-nowrap leading-5 @min-[6rem]/activity:hidden"
                  title={`Skupiny: ${groups}, lekce: ${lessons}`}
                >
                  {groups} / {lessons}
                </span>
              </div>
              {groups > 0 && (
                <div className="flex h-5 overflow-hidden rounded text-xs tabular-nums">
                  {[
                    {
                      count: attendance.unfilledEvents,
                      color: 'bg-danger-9 text-danger-12',
                      label: 'Chybí',
                    },
                    {
                      count: attendance.partiallyFilledEvents,
                      color: 'bg-danger-5 text-danger-12',
                      label: 'Částečně',
                    },
                    {
                      count: attendance.filledEvents,
                      color: 'bg-green-9 text-green-12',
                      label: 'Vyplněno',
                    },
                  ]
                    .filter((segment) => segment.count > 0)
                    .map((segment) => (
                      <span
                        key={segment.label}
                        className={`min-w-0 shrink-0 overflow-hidden ${segment.color}`}
                        style={{ width: `${(segment.count / attendanceTotal) * 100}%` }}
                        title={`${segment.label}: ${segment.count}`}
                      >
                        <span className="block truncate px-1 leading-5">
                          {Math.round((segment.count / attendanceTotal) * 100)}%
                        </span>
                      </span>
                    ))}
                </div>
              )}
            </div>
          </div>
        );
      })}
    </div>
  );
}

import { formatDisciplines } from '@/lib/disciplines';
import type {
  EventRegistrationAttendanceFragment,
  EventWithTrainerFragment,
} from '@/graphql/Event';
import { EventSummary } from '@/ui/EventSummary';
import { cn } from '@/lib/cn';
import {
  type EventViewer,
  formatEventName,
  numericFullFormatter,
  shortTimeFormatter,
} from '@/ui/format';
import { Popover, PopoverContent, PopoverTrigger } from '@/ui/popover';
import { useAuth } from '@/lib/auth';
import { differenceInMinutes } from 'date-fns';
import { EventConflictsBadge } from '@/calendar/EventConflictsBadge';
import { AttendanceStatsLink, AttendanceSummary } from '@/ui/EventAttendance.tsx';

export function EventButton({
  event,
  id,
  viewer,
  viewerId,
  showDate,
  attendance,
}: {
  event: EventWithTrainerFragment;
  id?: string;
  showDate?: boolean;
  viewer: EventViewer | 'auto';
  viewerId?: string;
  attendance?:
    'compact' | Pick<EventRegistrationAttendanceFragment, 'id' | 'status' | 'person'>[];
}) {
  const auth = useAuth();
  const start = new Date(event.since);
  const end = new Date(event.until);
  const duration = differenceInMinutes(end, start, { roundingMethod: 'round' });

  const perspective =
    viewer !== 'auto'
      ? viewer
      : event.eventTrainersList.some((x) =>
            viewerId ? x.personId === viewerId : auth.isMyPerson(x.personId),
          )
        ? 'trainer'
        : 'participant';

  let name = formatEventName(event, perspective);
  if (perspective === 'trainer' && name === 'Lekce')
    name = event.registrationInfo.canRegister ? 'Volná lekce' : '-';

  const disciplines =
    event.disciplines.length === 0 ||
    event.name?.includes('STT') ||
    event.name?.includes('LAT') ||
    /(?:^|[^\p{L}\p{N}])(kondi|perform)/iu.test(event.name ?? '')
      ? ''
      : formatDisciplines(event.disciplines);
  if (disciplines && event.type === 'GROUP') name += ` (${disciplines})`;

  return (
    <div
      id={id}
      className={cn(
        'group flex flex-col gap-1 rounded-lg',
        'leading-4 text-sm tabular-nums cursor-pointer appearance-none',
      )}
    >
      <Popover modal>
        <PopoverTrigger asChild>
          <div
            className={cn(
              'group grow flex min-w-0 items-center gap-3 p-2.5 rounded-lg',
              'leading-4 text-sm tabular-nums cursor-pointer appearance-none',
              event?.type === 'LESSON' && event.registrationInfo.canRegister
                ? 'hover:bg-green-3/80 bg-green-3 text-green-11'
                : 'hover:bg-accent-4',
            )}
          >
            <div className="text-neutral-11">
              {(showDate ? numericFullFormatter : shortTimeFormatter).format(start)}
            </div>
            <div className={cn('min-w-0 grow', event.isCancelled ? 'line-through' : '')}>
              {name}
            </div>
            <EventConflictsBadge eventId={event.id} className="text-accent-11" />
            {event.type !== 'LESSON' &&
              (attendance === 'compact' ? (
                <AttendanceStatsLink eventId={event.id} stats={event.stats} />
              ) : Array.isArray(attendance) ? (
                <AttendanceSummary
                  items={attendance}
                  // eslint-disable-next-line react-hooks/purity
                  future={new Date(event.since).getTime() > Date.now()}
                />
              ) : null)}
            {duration < 210 && <div className="text-neutral-11">{duration}&apos;</div>}
          </div>
        </PopoverTrigger>

        <PopoverContent align="start" className="flex flex-col gap-2">
          <EventSummary event={event} />
        </PopoverContent>
      </Popover>
    </div>
  );
}

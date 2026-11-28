import { BoundedDayPicker } from '@/calendar/BoundedDayPicker';
import {
  type CalendarView,
  type CalendarViewKey,
  CalendarViews,
} from '@/calendar/CalendarViews';
import { DateNavigator } from '@/calendar/DateNavigator';
import TimeGrid from '@/calendar/TimeGrid';
import { ViewPicker } from '@/calendar/ViewPicker';
import { type CreateEventDefaults } from '@/calendar/eventDefaults';
import {
  calendarGroupBy,
  type CalendarGroupBy,
  calendarGroupByOptions,
  calendarTypes,
  useCalendarData,
} from '@/calendar/useCalendarData';
import { MoveEventDocument } from '@/graphql/Event';
import { useAuth } from '@/lib/auth';
import { Spinner } from '@/ui/Spinner';
import { Dialog, DialogContent } from '@/ui/dialog';
import { EventForm } from '@/ui/event-form/EventForm';
import { buttonCls } from '@/ui/style';
import { FacetFilter } from '@/ui/FacetFilter';
import {
  DropdownMenu,
  DropdownMenuButton,
  DropdownMenuContent,
  DropdownMenuTrigger,
} from '@/ui/dropdown';
import { Check, ChevronDown, Square, SquareCheck } from 'lucide-react';
import { format, isSameDay, isValid, parseISO } from 'date-fns';
import { useSetAtom } from 'jotai';
import {
  createParser,
  parseAsArrayOf,
  parseAsBoolean,
  parseAsString,
  parseAsStringLiteral,
  useQueryStates,
} from 'nuqs';
import React from 'react';
import { usePathname } from 'next/navigation';
import { useMutation } from 'urql';
import { CalendarConflictsIndicator } from './CalendarConflictsIndicator';
import {
  calendarPreferencesAtom,
  dragListenersAtom,
  type ExternalDragSubject,
} from './state';
import {
  type CalendarClubEvent,
  type CalendarTrainer,
  type DateRange,
  type InteractionInfo,
} from './types';

const emptyArray: readonly [] = [];
const calendarDateParser = createParser({
  parse(value) {
    const date = parseISO(value);
    return isValid(date) && format(date, 'yyyy-MM-dd') === value ? date : null;
  },
  serialize: (date) => format(date, 'yyyy-MM-dd'),
  eq: isSameDay,
});
const preventDefault = (e: Event) => e.preventDefault();
const columnModes = ['all'] as const;

const standardViewKeys = ['month', 'week', 'work_week', 'day', 'agenda'] as const;
const boundedViewKeys = ['range', 'day', 'agenda'] as const;

export function Calendar({
  parent,
  initialDate,
  dateRange,
  onDropFromOutside,
  onRemove,
  availableTrainers,
  defaultGroupBy = 'trainer',
  scrollView = false,
}: {
  parent?: CreateEventDefaults['parent'];
  initialDate?: Date;
  dateRange?: DateRange;
  onDropFromOutside?: (
    subject: ExternalDragSubject,
    info: InteractionInfo,
  ) => void | Promise<void>;
  onRemove?: (event: CalendarClubEvent) => void | Promise<void>;
  availableTrainers?: readonly CalendarTrainer[];
  defaultGroupBy?: CalendarGroupBy;
  scrollView?: boolean;
}) {
  const parentId = parent?.id;
  const auth = useAuth();
  const pathname = usePathname();
  const setPreferences = useSetAtom(calendarPreferencesAtom);

  const defaultView = !dateRange ? 'agenda' : auth.isMember ? 'range' : 'day';
  const defaultOnlyMine = !!dateRange && auth.isMember;
  const availableViews: readonly CalendarViewKey[] = dateRange
    ? boundedViewKeys
    : standardViewKeys;

  const [defaultDate] = React.useState(() => initialDate ?? new Date());
  const [filters, setFilters] = useQueryStates(
    {
      my: parseAsBoolean.withDefault(defaultOnlyMine),
      conflicts: parseAsBoolean.withDefault(false),
      canRegister: parseAsBoolean.withDefault(false),
      v: parseAsStringLiteral(availableViews).withDefault(defaultView),
      columns: parseAsStringLiteral(columnModes),
      groupBy: parseAsStringLiteral(calendarGroupBy).withDefault(defaultGroupBy),
      date: calendarDateParser
        .withDefault(defaultDate)
        .withOptions({ clearOnDefault: false }),
      location: parseAsArrayOf(parseAsString).withDefault([]),
      trainers: parseAsArrayOf(parseAsString).withDefault([]),
      participants: parseAsArrayOf(parseAsString).withDefault([]),
      cohort: parseAsString,
      types: parseAsArrayOf(parseAsStringLiteral(calendarTypes)).withDefault([
        ...calendarTypes,
      ]),
    },
    { history: 'push' },
  );
  const { date, v: viewInput } = filters;
  const onlyMine = auth.personIds.length > 0 && filters.my;
  const setView = (v: CalendarViewKey) => {
    void setFilters({ v });
    if (pathname === '/rozpis') setPreferences((previous) => ({ ...previous, v }));
  };

  const rangeView = React.useMemo<CalendarView | undefined>(
    () =>
      dateRange && {
        component: TimeGrid,
        range: () => dateRange,
        label: CalendarViews.week.label,
        supportsGrouping: true,
      },
    [dateRange],
  );
  const view: CalendarView =
    viewInput === 'range' ? rangeView! : CalendarViews[viewInput];
  const setDragListeners = useSetAtom(dragListenersAtom);

  const { fetching, range, events, calendarEvents, resources, filterOptions, conflicts } =
    useCalendarData({
      view,
      date,
      filters: {
        ...filters,
        participants: {
          personIds: filters.participants.length > 0 ? filters.participants : undefined,
          cohortId: filters.cohort,
          onlyMine,
        },
        relevantOnly: !parentId && filters.location.length === 0,
      },
      parentId,
      availableTrainers,
      withCompetitions: !filters.canRegister && filters.types.includes('COMPETITION'),
      withBirthdays: !filters.canRegister && filters.types.includes('BIRTHDAY'),
    });
  const [, moveEvent] = useMutation(MoveEventDocument);
  const canManageEvents = events.some(auth.canManageEvent);

  const [creating, setCreating] = React.useState<CreateEventDefaults>();

  React.useEffect(() => {
    setDragListeners({
      onRemove,
      onDropFromOutside,
      ...(canManageEvents && {
        async onMove({ instance }: CalendarClubEvent, info: InteractionInfo) {
          const { resource } = info;
          await moveEvent({
            input: {
              id: instance.id,
              since: info.start.toISOString(),
              until: info.end.toISOString(),
              trainerPersonId: resource?.type === 'person' ? resource.id : null,
              locationId: resource?.type === 'location' ? resource.id : null,
              locationText: resource?.type === 'locationText' ? resource.id : null,
            },
          });
        },
        async onResize({ instance }: CalendarClubEvent, { start, end }: InteractionInfo) {
          await moveEvent({
            input: {
              id: instance.id,
              since: start.toISOString(),
              until: end.toISOString(),
            },
          });
        },
      }),
      onCreate(defaults: CreateEventDefaults) {
        const [locationId] = filters.location;
        if (!defaults.after && filters.location.length === 1 && locationId) {
          defaults = { ...defaults, locationId, locationText: '' };
        }
        setTimeout(() => setCreating((prev) => prev || defaults));
      },
      onDrillDown(date: Date) {
        if (!availableViews.includes('day')) return;
        void setFilters({ date, v: 'day' });
      },
    });
    return () => setDragListeners({});
  }, [
    onRemove,
    onDropFromOutside,
    canManageEvents,
    moveEvent,
    filters.location,
    availableViews,
    setFilters,
    setDragListeners,
  ]);

  const viewElement =
    fetching && !events ? null : (
      <view.component
        range={range}
        events={calendarEvents}
        backgroundEvents={emptyArray}
        resources={resources}
        primary={filters.groupBy.startsWith('day-') ? 'day' : 'resource'}
        showAllResources={filters.columns === 'all'}
      />
    );

  return (
    <>
      <div className="bg-neutral-0 p-2 gap-2 flex flex-wrap flex-col-reverse lg:flex-row items-center">
        <div className="print:hidden flex w-full min-w-0 max-w-full flex-1 flex-wrap items-start gap-2">
          {dateRange && (
            <BoundedDayPicker
              range={dateRange}
              date={date}
              view={viewInput}
              setDate={(date) => void setFilters({ date })}
              setView={setView}
            />
          )}
          {!dateRange && view.nav && (
            <DateNavigator
              date={date}
              setDate={(date) => void setFilters({ date })}
              view={view}
            />
          )}
          <ViewPicker view={viewInput} setView={setView} views={availableViews} />
          {!onlyMine && view.supportsGrouping && (
            <DropdownMenu>
              <DropdownMenuTrigger
                className={buttonCls({ variant: 'outline', size: 'sm' })}
              >
                {calendarGroupByOptions.find((x) => x.id === filters.groupBy)?.shortLabel}
                <ChevronDown />
              </DropdownMenuTrigger>
              <DropdownMenuContent>
                {calendarGroupByOptions.map(({ id, label }) => (
                  <DropdownMenuButton
                    key={id}
                    onSelect={() => {
                      void setFilters({ groupBy: id });
                      if (pathname === '/rozpis') {
                        setPreferences((previous) => ({ ...previous, groupBy: id }));
                      }
                    }}
                  >
                    <Check className={filters.groupBy === id ? undefined : 'invisible'} />
                    {label}
                  </DropdownMenuButton>
                ))}
                {(filters.groupBy === 'trainer' || filters.groupBy === 'day-trainer') && (
                  <>
                    <hr className="my-1 border-neutral-4" />
                    <DropdownMenuButton
                      onSelect={() => {
                        void setFilters((x) => ({
                          columns: x.columns === 'all' ? null : 'all',
                        }));
                      }}
                    >
                      {filters.columns === 'all' ? <SquareCheck /> : <Square />}
                      Zobrazit všechny trenéry
                    </DropdownMenuButton>
                  </>
                )}
              </DropdownMenuContent>
            </DropdownMenu>
          )}
          {auth.personIds.length > 0 && (
            <button
              type="button"
              className={buttonCls({
                variant: onlyMine ? 'primary' : 'outline',
                size: 'sm',
              })}
              onClick={() => void setFilters((previous) => ({ my: !previous.my }))}
            >
              Pouze moje
            </button>
          )}
          <button
            type="button"
            aria-pressed={filters.canRegister}
            className={buttonCls({
              variant: filters.canRegister ? 'primary' : 'outline',
              size: 'sm',
            })}
            onClick={() =>
              void setFilters((previous) => ({ canRegister: !previous.canRegister }))
            }
          >
            Pouze volné
          </button>
          {auth.isTrainer && (
            <button
              type="button"
              aria-pressed={filters.conflicts}
              className={buttonCls({
                variant: filters.conflicts ? 'primary' : 'outline',
                size: 'sm',
              })}
              onClick={() =>
                void setFilters((previous) => ({ conflicts: !previous.conflicts }))
              }
            >
              Pouze konfliktní
            </button>
          )}
          <FacetFilter
            label="Trenéři"
            value={filters.trainers}
            options={filterOptions.trainers}
            onChange={(trainers) => setFilters({ trainers })}
          />
          {auth.isMember && (
            <FacetFilter
              label="Účastníci"
              value={filters.participants}
              options={filterOptions.participants}
              onChange={(participants) => setFilters({ participants })}
            />
          )}
          <FacetFilter
            label="Skupina"
            value={filters.cohort ? [filters.cohort] : []}
            options={filterOptions.cohorts}
            onChange={(cohorts) => setFilters({ cohort: cohorts.at(-1) ?? null })}
          />
          <FacetFilter
            label="Typy"
            value={filters.types}
            defaultValue={calendarTypes}
            options={filterOptions.types}
            onChange={(types) => setFilters({ types })}
          />
          <FacetFilter
            label="Místa"
            value={filters.location}
            options={filterOptions.locations}
            onChange={(location) => setFilters({ location })}
          />
          {fetching && <Spinner />}
        </div>

        {!dateRange && <span className="px-3 text-right">{view.label(range)}</span>}
      </div>

      {scrollView ? (
        <div className="flex min-h-0 flex-1 flex-col overflow-y-auto overscroll-contain">
          {viewElement}
        </div>
      ) : (
        viewElement
      )}

      {auth.isMember && (
        <CalendarConflictsIndicator conflicts={conflicts} fetching={fetching} />
      )}

      {auth.canCreateEvent && (
        <Dialog
          open={!!creating}
          onOpenChange={(open) => {
            if (!open) setTimeout(() => setCreating(undefined));
          }}
          modal={false}
        >
          <DialogContent className="sm:max-w-xl" onOpenAutoFocus={preventDefault}>
            {creating && <EventForm {...creating} events={events} parent={parent} />}
          </DialogContent>
        </Dialog>
      )}
    </>
  );
}

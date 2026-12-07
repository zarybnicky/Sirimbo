import type { CalendarDataQuery, EventWithTrainerFragment } from '@/graphql/Event';
import type { CompetitionEntry, CompetitionOfficialAssignment } from '@/ui/Competitions';
import type { EventType } from '@/graphql';

// Selectable types; RESERVATION and HOLIDAY remain valid for legacy records.
export const eventTypes = [
  'LESSON',
  'GROUP',
  'CAMP',
] as const satisfies readonly EventType[];

export type DateRange = {
  since: Date;
  until: Date;
};

export type CalendarTrainer = {
  id: string;
  name: string;
};

type CalendarItemBase = {
  start: Date;
  end: Date;
  id: string;
  resourceKeys: readonly string[];
};

export type CalendarEvent = CalendarItemBase & {
  kind: 'event';
  event: EventWithTrainerFragment &
    Pick<NonNullable<CalendarDataQuery['eventsList']>[number], 'attendance'>;
  __isPreview?: boolean;
};

export type CalendarCompetition = CalendarItemBase & {
  kind: 'competition';
  title: string;
  event: NonNullable<CalendarDataQuery['federationEvents']>['nodes'][number];
  date: string;
  entries: readonly CompetitionEntry[];
  collapsedEntries: readonly CompetitionEntry[];
  officials?: readonly CompetitionOfficialAssignment[];
  collapsedOfficials: readonly CompetitionOfficialAssignment[];
};

export type CalendarBirthday = CalendarItemBase & {
  kind: 'birthday';
  person: {
    id: string;
    name: string;
    firstName: string;
    lastName: string;
  };
  date: string;
};

export type CalendarItem = CalendarEvent | CalendarCompetition | CalendarBirthday;

export type ResourceRef =
  | { type: 'person' | 'location' | 'locationText'; id: string }
  | { type: 'competition' | 'unassigned' };

export type Resource = ResourceRef & { name: string };

export function resourceKey(resource?: ResourceRef): string {
  if (!resource) return '__nothing__';
  return 'id' in resource ? `${resource.type}:${resource.id}` : resource.type;
}

export type ViewProps = {
  range: DateRange;
  events: readonly CalendarItem[];
  backgroundEvents: readonly CalendarItem[];
  resources: readonly Resource[];
  primary?: 'resource' | 'day';
  showAllResources?: boolean;
};

export type DragAction = 'resize' | 'move';

export type DragDirection = 'UP' | 'DOWN' | 'LEFT' | 'RIGHT';

export type InteractionInfo = {
  start: Date;
  end: Date;
  resource?: Resource;
};

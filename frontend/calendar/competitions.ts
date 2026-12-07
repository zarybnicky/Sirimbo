import type { CalendarDataQuery } from '@/graphql/Event';
import type {
  CompetitionFragment,
  CompetitionParticipationFragment,
} from '@/graphql/CompetitionParticipation';
import type { OfficialRole } from '@/graphql';
import type { OfficialPersonFragment } from '@/graphql/Federation';
import { unique, uniqueBy } from 'remeda';

export type CompetitionEntry = CompetitionParticipationFragment & {
  competition: CompetitionFragment;
};

export type CompetitionOfficialAssignment = {
  role: OfficialRole;
  person: OfficialPersonFragment | null;
};

export function federationCalendarDays(
  events: NonNullable<CalendarDataQuery['federationEvents']>['nodes'] = [],
) {
  return events.flatMap((event) => {
    const selected = Map.groupBy(event.selected, (p) => p.date);
    const club = Map.groupBy(event.club ?? [], (p) => p.date);
    const officials = Map.groupBy(event.officials, (o) => o.date);
    return unique([...selected.keys(), ...officials.keys()])
      .toSorted()
      .map((date) => ({
        event,
        date,
        selected: selected.get(date) ?? [],
        participations: uniqueBy(
          [...(selected.get(date) ?? []), ...(club.get(date) ?? [])],
          (p) => `${p.competitionId}:${p.competitorId}`,
        ),
        officials: officials.get(date) ?? [],
      }));
  });
}

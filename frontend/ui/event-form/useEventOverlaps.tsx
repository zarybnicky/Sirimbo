import { EventFormOverlapsDocument } from '@/graphql/EventConflicts';
import { dateTimeFormatter, formatEventName } from '@/ui/format';
import { AlertTriangle } from 'lucide-react';
import { unique } from 'remeda';
import { useQuery } from 'urql';

type DraftEvent = {
  since: string;
  until: string;
  itemId?: string | null;
  isCancelled?: boolean;
  personIds: string[];
};

export function useEventOverlaps(drafts: DraftEvent[], parentId?: string | null) {
  const active = drafts.filter(
    (x) => !x.isCancelled && Date.parse(x.since) < Date.parse(x.until),
  );
  const personIds = unique(active.flatMap((x) => x.personIds)).toSorted();
  const start =
    active.length > 0
      ? new Date(Math.min(...active.map((x) => Date.parse(x.since)))).toISOString()
      : '';
  const end =
    active.length > 0
      ? new Date(Math.max(...active.map((x) => Date.parse(x.until)))).toISOString()
      : '';
  const paused = active.length === 0 || personIds.length === 0;
  const [{ data, fetching, error }] = useQuery({
    query: EventFormOverlapsDocument,
    variables: { personIds, range: { start, end } },
    pause: paused,
  });
  if (paused || fetching || error) return { byPerson: {}, byEvent: [] };

  const byPerson: Record<string, string[]> = {};
  const byEvent: string[][] = drafts.map(() => []);

  for (const event of data?.eventsList ?? []) {
    if (event.id === parentId || drafts.some((x) => x.itemId === event.id)) continue;
    const participants = new Map(
      [...event.eventTrainersList, ...event.registrationsList].flatMap((x) =>
        x.personId ? [[x.personId, x.person?.name] as const] : [],
      ),
    );

    for (const [index, draft] of drafts.entries()) {
      if (
        !active.includes(draft) ||
        (draft.itemId && event.parentId === draft.itemId) ||
        Date.parse(event.since) >= Date.parse(draft.until) ||
        Date.parse(event.until) <= Date.parse(draft.since)
      )
        continue;
      for (const id of new Set(draft.personIds)) {
        const name = participants.get(id);
        if (!name) continue;
        const line = `${name}: ${formatEventName(event)} (${dateTimeFormatter.formatRange(new Date(event.since), new Date(event.until))})`;
        (byPerson[id] ??= []).push(line);
        byEvent[index]!.push(line);
      }
    }
  }
  return { byPerson, byEvent };
}

export function EventOverlapWarning({ lines }: { lines?: string[] }) {
  if (!lines?.length) return null;
  return (
    <span
      title={`Časový konflikt:\n${[...new Set(lines)].join('\n')}`}
      className="inline-flex text-accent-11"
    >
      <AlertTriangle className="size-4" />
    </span>
  );
}

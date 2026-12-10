import { formatDisciplines } from '@/lib/disciplines';
import type { TrainingDiscipline } from '@/graphql';
import {
  AddressDomain,
  EventType,
  OfficialRole,
  PaymentStatus,
  ScoreComponent,
  ScoringMethod,
} from '@/graphql';
import type { PaymentFragment } from '@/graphql/Payment';
import { isTruthy } from 'remeda';

const pluralRules = new Intl.PluralRules('cs-CZ');

export function formatCount(
  count: number,
  forms: Partial<Record<Intl.LDMLPluralRule, string>> & { other: string },
) {
  return `${count} ${forms[pluralRules.select(count)] ?? forms.other}`;
}

export const listFormatter = new Intl.ListFormat('cs-CZ', {
  type: 'conjunction',
  style: 'long',
});

export const scoringMethodLabels: Record<ScoringMethod, string> = {
  SKATING_MARKS: 'Marks',
  SKATING_PLACES: 'Skating',
  AJS_3_0: 'AJS 3.0',
};

export const numberFormatter = new Intl.NumberFormat('cs-CZ', {
  maximumFractionDigits: 3,
});

export function formatRanking({
  ranking,
  rankingTo,
}: {
  ranking: number | null;
  rankingTo: number | null;
}) {
  if (ranking === null) return '';
  return ranking + (rankingTo && rankingTo !== ranking ? `–${rankingTo}` : '') + '.';
}

export function formatPointsAndFinals(
  value:
    | { pointGain: string | null; finalGain: string | null }
    | { points: string; domesticFinals: number; foreignFinals: number }
    | null
    | undefined,
  variant: 'total' | 'gain' = 'total',
) {
  if (!value) return '';
  const points = 'points' in value ? value.points : value.pointGain;
  const finals =
    'points' in value ? value.domesticFinals + value.foreignFinals : value.finalGain;
  const prefix = variant === 'gain' ? '+' : '';
  return [
    !points ? '' : `${prefix}${numberFormatter.format(Number(points))}b`,
    !finals || (variant === 'gain' && Number(finals) === 0)
      ? ''
      : `${numberFormatter.format(Number(finals))}F`,
  ]
    .filter(isTruthy)
    .join('\u202F');
}

export function formatJudgeScore(
  value:
    | {
        component: ScoreComponent;
        score: string;
        rawScore: string | null;
      }
    | undefined,
) {
  if (!value) return '–';
  if (value.rawScore && /\([wd]\)$/.test(value.rawScore)) return value.rawScore;
  if (value.component !== 'MARK') return numberFormatter.format(Number(value.score));
  return Number(value.score) ? '×' : '–';
}

export function formatResultStatus(value: string | null | undefined) {
  const status = value?.toLowerCase();
  if (!status || status === 'normal' || status === 'present') return '';
  return status === 'retirement'
    ? 'retired'
    : status === 'noshow'
      ? 'no show'
      : status.replaceAll('_', ' ');
}

const eventTypes: { [type in EventType]: string } = {
  LESSON: 'Lekce',
  CAMP: 'Soustředění',
  HOLIDAY: 'Prázdniny',
  RESERVATION: 'Nabídka',
  GROUP: 'Společná',
};
export const formatEventType = (type: EventType | null | undefined) =>
  type ? eventTypes[type] : '';

const seriesNames: Record<EventType, string> = {
  LESSON: 'Série lekcí',
  CAMP: 'Série soustředění',
  HOLIDAY: 'Série prázdnin',
  RESERVATION: 'Série nabídek',
  GROUP: 'Série společných',
};

export function formatEventSeriesType(events: readonly { type: EventType | null }[]) {
  const type = events[0]?.type;
  return type && events.every((e) => e.type === type)
    ? seriesNames[type]
    : 'Série událostí';
}

const roleNames: Record<OfficialRole, string> = {
  ADJUDICATOR: 'Porota',
  CHAIRPERSON: 'Vedoucí\u00A0soutěže',
  INVIGILATOR: 'Odborný dozor',
  LEAD_SCRUTINEER: 'Hlavní\u00A0sčitatel',
  SCRUTINEER: 'Sčitatel',
};
export const formatOfficialRole = (role: OfficialRole) => roleNames[role];

export type EventViewer = 'neutral' | 'trainer' | 'participant';

export function formatTrainerLabel(
  name: string | undefined,
  useInitials: boolean,
): string {
  if (!name) return '';
  if (!useInitials) return name;

  const sanitized = name
    .replaceAll(/\b(Mgr\.|Ing\.|Bc\.)\s*/g, '')
    .normalize('NFKD')
    .replaceAll(/[^A-Z]/g, '');

  return sanitized || name;
}

type MaybeRegistration = {
  person: { name?: string | null } | null | undefined;
  couple: { shortName: string } | null | undefined;
};

export const formatParticipant = ({ person, couple }: MaybeRegistration) =>
  person?.name || couple?.shortName || '';

export const formatEventName = (
  event:
    | {
        name: string | null;
        type: EventType | null;
        disciplines?: readonly (TrainingDiscipline | null)[];
        targetCohortsList?: readonly { cohort: { name: string } | null }[];
        registrations: {
          nodes: MaybeRegistration[] | null;
        } | null;
        eventTrainersList:
          | {
              person: {
                name?: string | null;
              } | null;
            }[]
          | null;
      }
    | null
    | undefined,
  viewer: EventViewer = 'trainer',
  useTrainerInitials = false,
) => {
  if (!event) return;
  if (event.name) return event.name;

  if (event.type === 'GROUP') {
    const cohorts = event.targetCohortsList?.flatMap((x) => x.cohort?.name ?? []) ?? [];
    if (cohorts.length > 0) {
      const cohortName = listFormatter.format(cohorts);
      return [cohortName, formatDisciplines(event.disciplines ?? [])]
        .filter(Boolean)
        .join(' ');
    }
  }

  const registrations = event.registrations?.nodes;
  const type = formatEventType(event.type);
  const trainers = listFormatter.format(
    event.eventTrainersList?.flatMap((x) =>
      x.person?.name ? formatTrainerLabel(x.person.name, useTrainerInitials) : [],
    ) ?? [],
  );
  if (viewer === 'participant' && event.type === 'LESSON') {
    return [type, trainers].filter(Boolean).join(': ');
  }
  if (viewer === 'neutral') {
    const participants =
      event.type === 'LESSON'
        ? listFormatter.format(
            registrations?.map(formatParticipant).filter(isTruthy) ?? [],
          )
        : '';
    return event.type === 'LESSON'
      ? `${trainers} / ${participants || '-'}`
      : [type, trainers].filter(isTruthy).join(': ');
  }
  if (event.type === 'LESSON' && registrations?.length)
    return listFormatter.format(registrations.map(formatParticipant).filter(isTruthy));

  if (event.type === 'RESERVATION') return [type, trainers].filter(Boolean).join(': ');
  return type;
};

export const monthFormatter = new Intl.DateTimeFormat('cs-CZ', {
  month: 'long',
  year: 'numeric',
});

export const monthNameFormatter = new Intl.DateTimeFormat('cs-CZ', {
  month: 'long',
});

export const weekdayFormatter = new Intl.DateTimeFormat('cs-CZ', {
  weekday: 'long',
});

export const dayFormatter = new Intl.DateTimeFormat('cs-CZ', {
  weekday: 'short',
  day: 'numeric',
  month: 'numeric',
});

export const longDayFormatter = new Intl.DateTimeFormat('cs-CZ', {
  weekday: 'long',
  day: 'numeric',
  month: 'numeric',
});

export const fullDateFormatter = new Intl.DateTimeFormat('cs-CZ', {
  dateStyle: 'long',
});

export const dateTimeFormatter = new Intl.DateTimeFormat('cs-CZ', {
  dateStyle: 'long',
  timeStyle: 'short',
});

export const numericDateFormatter = new Intl.DateTimeFormat('cs-CZ', {
  day: 'numeric',
  month: 'numeric',
});

export const shortTimeFormatter = new Intl.DateTimeFormat('cs-CZ', {
  timeStyle: 'short',
});

const numericFullDateFormatter = new Intl.DateTimeFormat('cs-CZ', {
  day: 'numeric',
  month: 'numeric',
  year: 'numeric',
});

export function formatDateOnly(value: string | null | undefined) {
  if (!value) return '';
  return numericFullDateFormatter.format(
    new Date(value.length > 10 ? value : `${value}T00:00:00`),
  );
}

export function formatDateOnlyRange(
  start: string | null | undefined,
  end: string | null | undefined,
) {
  if (!start) return '';
  if (end) {
    return numericFullDateFormatter.formatRange(
      new Date(start.length > 10 ? start : `${start}T00:00:00`),
      new Date(end.length > 10 ? end : `${end}T00:00:00`),
    );
  }
  return numericFullDateFormatter.format(
    new Date(start.length > 10 ? start : `${start}T00:00:00`),
  );
}

function createCompactFormatter(options: Intl.DateTimeFormatOptions = {}) {
  const formatter = new Intl.DateTimeFormat('cs-CZ', options);
  return {
    format(value?: Date | number) {
      return formatter.format(value).replaceAll(/\.\s+/g, '.');
    },
  };
}

export const compactDateFormatter = createCompactFormatter({
  year: '2-digit',
  month: '2-digit',
  day: '2-digit',
});
export const numericFullFormatter = createCompactFormatter({
  year: '2-digit',
  month: '2-digit',
  day: '2-digit',
  hour: '2-digit',
  minute: '2-digit',
  second: '2-digit',
  hour12: false,
});

const hoursFormatter = new Intl.NumberFormat('cs-CZ', {
  style: 'unit',
  unit: 'hour',
  maximumFractionDigits: 1,
  minimumFractionDigits: 0,
});

const minutesFormatter = new Intl.NumberFormat('cs-CZ', {
  style: 'unit',
  unit: 'minute',
});

export function formatDuration(minutes: number) {
  if (minutes < 60) return minutesFormatter.format(minutes);
  return hoursFormatter.format(minutes / 60);
}

const countdownFormatter = new Intl.DurationFormat('cs-CZ', {
  style: 'short',
});

export function formatStartsIn(now: Date, start: Date) {
  const diffMs = start.getTime() - now.getTime();
  const diffMinutes = Math.max(0, Math.round(diffMs / 60_000));
  if (diffMinutes <= 0) return 'právě probíhá';
  return `za ${countdownFormatter.format({
    hours: Math.floor(diffMinutes / 60),
    minutes: diffMinutes % 60,
  })}`;
}

const kilobytesFormatter = new Intl.NumberFormat('cs-CZ', {
  style: 'unit',
  unit: 'kilobyte',
  maximumFractionDigits: 0,
  roundingMode: 'ceil',
});

const megabytesFormatter = new Intl.NumberFormat('cs-CZ', {
  style: 'unit',
  unit: 'megabyte',
  maximumFractionDigits: 1,
});

export function formatFileSize(value: string) {
  const bytes = Number(value);
  if (bytes < 1_000_000) return kilobytesFormatter.format(bytes / 1000);
  return megabytesFormatter.format(bytes / 1_000_000);
}

const currencyFormatters = new Map<string, Intl.NumberFormat>();

export const paymentStatusLabels: Record<PaymentStatus, string> = {
  PAID: 'Zaplaceno',
  UNPAID: 'Nezaplaceno',
  TENTATIVE: 'Předběžná',
};

export const moneyFormatter = {
  format(
    price:
      | {
          amount?: string | number | null;
          currency: string | null;
        }
      | {
          balance?: string | number | null;
          currency: string | null;
        }
      | null
      | undefined,
  ) {
    if (!price || ('amount' in price && price.amount === null)) return null;
    const currency = price.currency ?? 'CZK';
    let formatter = currencyFormatters.get(currency);
    if (!formatter) {
      formatter = new Intl.NumberFormat('cs-CZ', {
        minimumFractionDigits: 0,
        maximumFractionDigits: 2,
        currency,
        style: 'currency',
      });
      currencyFormatters.set(currency, formatter);
    }
    const amountString =
      ('balance' in price
        ? price.balance
        : 'amount' in price
          ? price.amount
          : undefined) ?? '0';
    return formatter.format(
      typeof amountString === 'string' ? Number.parseFloat(amountString) : amountString,
    );
  },
};

export const formatOpenDateRange = (item: {
  since: string | null;
  until: string | null;
}) =>
  item.until && item.since
    ? fullDateFormatter.formatRange(new Date(item.since), new Date(item.until))
    : item.since
      ? `od ${fullDateFormatter.format(new Date(item.since))}`
      : item.until
        ? `do ${fullDateFormatter.format(new Date(item.until))}`
        : '';

export function describePosting(
  payment?: PaymentFragment | null | undefined,
  viewer: EventViewer | { personId: string | null } = 'neutral',
) {
  if (!payment) return '';
  if (payment.cohortSubscription) {
    return `Příspěvky ${payment.cohortSubscription.cohort?.name}`;
  }
  const event = payment.event;
  if (!event?.type) return '';
  if (typeof viewer !== 'string') {
    const personId = viewer.personId;
    viewer = !personId
      ? 'neutral'
      : event.eventTrainersList.some((x) => x.personId === personId)
        ? 'trainer'
        : 'participant';
  }
  return formatEventName(event, viewer);
}

export function capitalize(x: string | undefined | null) {
  if (!x) return '';
  return x.slice(0, 1).toUpperCase() + x.slice(1);
}

export function formatAddress(address?: AddressDomain | null) {
  if (!address) return '';

  const streetParts = [
    address.street,
    [address.conscriptionNumber, address.orientationNumber].filter(Boolean).join('/'),
  ]
    .filter(Boolean)
    .join(' ');

  return [
    streetParts,
    address.district,
    [address.postalCode, address.city].filter(Boolean).join(' '),
    address.region,
  ]
    .filter(Boolean)
    .join(', ');
}

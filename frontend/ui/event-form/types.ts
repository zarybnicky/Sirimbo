import { disciplineSchema } from '@/lib/disciplines';
import type { Control } from 'react-hook-form';
import { z } from 'zod';

export const EventFormSchema = z.object({
  disciplines: z.array(disciplineSchema).prefault([]),
  name: z.string().prefault(''),
  type: z.enum(['CAMP', 'LESSON', 'RESERVATION', 'HOLIDAY', 'GROUP']).prefault('LESSON'),
  locationId: z.string().prefault('none'),
  locationText: z.string().prefault(''),
  capacity: z.number().prefault(0),
  capacityUnit: z.enum(['PEOPLE', 'REGISTRATIONS']).prefault('PEOPLE'),
  isVisible: z.boolean().prefault(false),
  isPublic: z.boolean().prefault(false),
  hasPublicDetails: z.boolean().prefault(false),
  enableNotes: z.boolean().prefault(false),
  registrationPeriod: z.object({
    start: z.object({ value: z.string(), inclusive: z.boolean() }).nullable(),
    end: z.object({ value: z.string(), inclusive: z.boolean() }).nullable(),
  }).nullable().prefault({ start: null, end: null }),
  instances: z.array(
    z.object({
      itemId: z.string().nullable().prefault(null),
      since: z.string(),
      until: z.string(),
      isCancelled: z.boolean().prefault(false),
    }),
  ),
  trainers: z
    .array(
      z.object({
        personId: z.string(),
        lessonsOffered: z.number().nullish().prefault(null),
      }),
    )
    .prefault([]),
  cohortIds: z.array(z.string()).prefault([]),
  registrations: z
    .array(
      z.object({
        personId: z.string().nullable().prefault(null),
        coupleId: z.string().nullable().prefault(null),
        cohortIds: z.array(z.string()).prefault([]),
        isCancelled: z.boolean().prefault(false),
      }),
    )
    .prefault([]),
});

export type EventFormInput = z.input<typeof EventFormSchema>;
export type EventFormType = z.infer<typeof EventFormSchema>;
export type EventFormControl = Control<EventFormInput, unknown, EventFormType>;

export type EventParticipantOption = {
  id: string;
  label: string;
  isExternal: boolean;
  personId: string | null;
  coupleId: string | null;
  personIds: string[];
  person: { id: string; name: string } | null;
  couple: { id: string; shortName: string } | null;
};

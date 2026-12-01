import type { TrainingDiscipline } from '@/graphql';
import { z } from 'zod';

export const disciplineSchema = z.enum(['STANDARD', 'LATIN', 'CONDITIONING']);
export const disciplineOptions: { value: TrainingDiscipline; label: string }[] = [
  { value: 'STANDARD', label: 'STT' },
  { value: 'LATIN', label: 'LAT' },
  { value: 'CONDITIONING', label: 'Kondi' },
];

export function formatEventDisciplines(values: readonly (TrainingDiscipline | null)[]) {
  return values
    .flatMap((value) => disciplineOptions.find((x) => x.value === value)?.label ?? [])
    .join('/');
}

export function formatTrainerDisciplines(values: readonly (TrainingDiscipline | null)[]) {
  return disciplineOptions
    .filter((x) => values.includes(x.value))
    .map((x) => x.label)
    .join('/');
}

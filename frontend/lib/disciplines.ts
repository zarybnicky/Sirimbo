import type { TrainingDiscipline } from '@/graphql';
import { z } from 'zod';

export const disciplineSchema = z.enum(['STANDARD', 'LATIN', 'CONDITIONING']);
export const disciplineOptions: { value: TrainingDiscipline; label: string }[] = [
  { value: 'STANDARD', label: 'STT' },
  { value: 'LATIN', label: 'LAT' },
  { value: 'CONDITIONING', label: 'Kondi' },
];

export function formatDisciplines(values: readonly (TrainingDiscipline | null)[]) {
  return values
    .flatMap((value) => disciplineOptions.find((x) => x.value === value)?.label ?? [])
    .join('/');
}

import type { TrainingDiscipline } from '@/graphql';
import { z } from 'zod';

export const disciplineSchema = z.enum(['STANDARD', 'LATIN', 'CONDITIONING']);
export const disciplines: { [key in TrainingDiscipline]: string } = {
  STANDARD: 'STT',
  LATIN: 'LAT',
  CONDITIONING: 'Kondi',
};
export const disciplineOptions: { value: TrainingDiscipline; label: string }[] =
  Object.entries(disciplines).map(([value, label]) => ({
    value: value as TrainingDiscipline,
    label,
  }));

export function formatDisciplines(values: readonly (TrainingDiscipline | null)[]) {
  return values.flatMap((x) => (x ? disciplines[x] : [])).join('/');
}

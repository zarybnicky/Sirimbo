import type { TrainingDiscipline } from '@/graphql';
import { disciplineOptions } from '@/lib/disciplines';
import { SequencePickerField } from '@/ui/fields/SequencePickerField';
import type { EventFormControl, EventFormInput } from './types';
import React from 'react';
import { useFormState, useWatch, type UseFormSetValue } from 'react-hook-form';

export function EventDisciplinesField({
  control,
  setValue,
  mode,
  trainerOptions,
}: {
  control: EventFormControl;
  setValue: UseFormSetValue<EventFormInput>;
  mode: 'create' | 'edit';
  trainerOptions?: readonly {
    person: { id: string } | null;
    disciplines: readonly (TrainingDiscipline | null)[];
  }[];
}) {
  const { dirtyFields, touchedFields } = useFormState({ control, name: 'disciplines' });
  const edited = !!dirtyFields.disciplines || !!touchedFields.disciplines;
  const trainers = useWatch({ control, name: 'trainers' });
  const trainerId = trainers?.length === 1 ? trainers[0]?.personId : undefined;
  const suggested = trainerOptions
    ?.find((x) => x.person?.id === trainerId)
    ?.disciplines.filter((x) => x !== null);
  const singleDiscipline = suggested?.length === 1 ? suggested[0] : undefined;

  React.useEffect(() => {
    if (mode === 'edit' || edited || (trainerId && !trainerOptions)) return;
    setValue('disciplines', singleDiscipline ? [singleDiscipline] : []);
  }, [mode, trainerId, singleDiscipline, trainerOptions, setValue, edited]);

  return (
    <SequencePickerField
      control={control}
      name="disciplines"
      emptyText="Náplň"
      options={disciplineOptions}
    />
  );
}

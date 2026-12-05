import { EventDescriptionDocument, UpdateEventDocument } from '@/graphql/Event';
import { RichTextEditor } from '@/ui/fields/richtext';
import { FormError, useFormResult } from '@/ui/form';
import { SubmitButton } from '@/ui/submit';
import React from 'react';
import { useMutation, useQuery } from 'urql';
import { z } from 'zod';
import { useForm } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';

const Form = z.object({
  description: z.string(),
});

export function EditEventDescriptionForm({ id }: { id: string }) {
  const { onSuccess } = useFormResult();
  const [result, update] = useMutation(UpdateEventDocument);
  const [{ data }] = useQuery({ query: EventDescriptionDocument, variables: { id } });
  const event = data?.event;

  const { control, handleSubmit } = useForm({
    resolver: zodResolver(Form),
    values: event ? { description: event.description ?? '' } : undefined,
    resetOptions: {
      keepDirtyValues: true,
      keepTouched: true,
      keepErrors: true,
    },
  });

  const onSubmit = async (patch: z.infer<typeof Form>) => {
    const result = await update({ id, patch });
    if (!result.error) onSuccess();
  };

  return (
    <form className="grid gap-2" onSubmit={handleSubmit(onSubmit)}>
      <FormError error={result.error} />

      <div className="max-w-full">
        <RichTextEditor name="description" control={control} />
      </div>

      <div className="flex flex-wrap gap-4">
        <SubmitButton control={control}>Uložit</SubmitButton>
      </div>
    </form>
  );
}

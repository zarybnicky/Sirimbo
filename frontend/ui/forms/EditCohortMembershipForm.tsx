import { DialogTitle } from '@/ui/dialog';
import {
  CohortMembershipDocument,
  UpdateCohortMembershipDocument,
} from '@/graphql/Memberships';
import { DateField } from '@/ui/fields/date';
import { FormError, useFormResult } from '@/ui/form';
import { SubmitButton } from '@/ui/submit';
import { useMutation, useQuery } from 'urql';
import { z } from 'zod';
import { useForm } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';

const Form = z.object({
  since: z.iso.datetime({ offset: true, error: 'Zadejte začátek členství' }),
  until: z.iso.datetime({ offset: true }).nullable().prefault(null),
});

export function EditCohortMembershipForm({ id }: { id: string }) {
  const { onSuccess } = useFormResult();
  const [query] = useQuery({
    query: CohortMembershipDocument,
    variables: { id },
    pause: !id,
  });
  const [result, update] = useMutation(UpdateCohortMembershipDocument);

  const item = query.data?.cohortMembership;
  const { control, handleSubmit, setError } = useForm({
    resolver: zodResolver(Form),
    values: item
      ? {
          since: item.since,
          until: item.until ?? undefined,
        }
      : undefined,
    resetOptions: {
      keepDirtyValues: true,
      keepTouched: true,
      keepErrors: true,
    },
  });

  const onSubmit = async (patch: z.infer<typeof Form>) => {
    if (!item || query.error) return;
    const result = await update({ id, patch });
    if (result.error) {
      setError('root.server', { message: result.error.message });
      return;
    }
    onSuccess();
  };

  return (
    <form className="grid gap-2" onSubmit={handleSubmit(onSubmit)}>
      <DialogTitle>
        Upravit členství {item?.person?.name} ve skupině {item?.cohort?.name}
      </DialogTitle>
      <FormError error={result.error || query.error} />
      {!query.fetching && !query.error && !item && <p>Záznam nebyl nalezen.</p>}

      <DateField control={control} name="since" label="Členství od" />
      <DateField control={control} name="until" label="Členství do" clearable />

      <SubmitButton control={control} disabled={!item || !!query.error}>
        Uložit
      </SubmitButton>
    </form>
  );
}

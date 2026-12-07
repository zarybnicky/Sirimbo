import { DialogTitle } from '@/ui/dialog';
import { UpdateUserProxyDocument, UserProxyDocument } from '@/graphql/Memberships';
import { DateField } from '@/ui/fields/date';
import { FormError, useFormResult } from '@/ui/form';
import { SubmitButton } from '@/ui/submit';
import { useMutation, useQuery } from 'urql';
import { z } from 'zod';
import { useForm } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';

const Form = z.object({
  since: z.iso.datetime({ offset: true }).nullable().prefault(null),
  until: z.iso.datetime({ offset: true }).nullable().prefault(null),
});

export function EditUserProxyForm({ id }: { id: string }) {
  const { onSuccess } = useFormResult();
  const [query] = useQuery({ query: UserProxyDocument, variables: { id }, pause: !id });
  const [result, update] = useMutation(UpdateUserProxyDocument);

  const item = query.data?.userProxy;
  const { control, handleSubmit, setError } = useForm({
    resolver: zodResolver(Form),
    values: item
      ? {
          since: item.since,
          until: item.until,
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
      <DialogTitle>Upravit přístup pro osobu {item?.person?.name}</DialogTitle>
      <FormError error={result.error || query.error} />
      {!query.fetching && !query.error && !item && <p>Záznam nebyl nalezen.</p>}

      <div>
        {item?.user?.uEmail}, {item?.user?.uLogin}
      </div>

      <DateField control={control} name="since" label="Platné od" clearable />
      <DateField control={control} name="until" label="Platné do" clearable />

      <SubmitButton control={control} disabled={!item || !!query.error}>
        Uložit
      </SubmitButton>
    </form>
  );
}

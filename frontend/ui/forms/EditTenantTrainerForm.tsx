import { disciplineSchema, disciplineOptions } from '@/lib/disciplines';
import { FacetFilter } from '@/ui/FacetFilter';
import { DialogTitle } from '@/ui/dialog';
import {
  TenantTrainerDocument,
  UpdateTenantTrainerDocument,
} from '@/graphql/Memberships';
import { CheckboxElement } from '@/ui/fields/checkbox';
import { DatePickerElement } from '@/ui/fields/date';
import { TextFieldElement } from '@/ui/fields/text';
import { FormError, useFormResult } from '@/ui/form';
import { SubmitButton } from '@/ui/submit';
import { useMutation, useQuery } from 'urql';
import { z } from 'zod';
import { Controller, useForm } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';

const Form = z.object({
  disciplines: z.array(disciplineSchema).prefault([]),
  since: z.date().nullish().prefault(null),
  until: z.date().nullish().prefault(null),
  memberPrice: z.number().optional().nullish().prefault(null),
  guestPrice: z.number().optional().nullish().prefault(null),
  memberPayout: z.number().optional().nullish().prefault(null),
  guestPayout: z.number().optional().nullish().prefault(null),
  createPayoutPayments: z.boolean().optional().prefault(true),
  isVisible: z.boolean().optional().prefault(true),
  isExternal: z.boolean().optional().prefault(false),
});

export function EditTenantTrainerForm({ id }: { id: string }) {
  const { onSuccess } = useFormResult();
  const [query] = useQuery({
    query: TenantTrainerDocument,
    variables: { id },
    pause: !id,
  });
  const [result, update] = useMutation(UpdateTenantTrainerDocument);

  const item = query.data?.tenantTrainer;
  const { control, handleSubmit, setError } = useForm({
    resolver: zodResolver(Form),
    values: item
      ? {
          disciplines: item.disciplines.filter((x) => x !== null),
          since: item.since ? new Date(item.since) : null,
          until: item.until ? new Date(item.until) : null,
          memberPrice: Number.parseFloat(item.memberPrice45MinAmount || '0') || null,
          guestPrice: Number.parseFloat(item.guestPrice45MinAmount || '0') || null,
          memberPayout: Number.parseFloat(item.memberPayout45MinAmount || '0') || null,
          guestPayout: Number.parseFloat(item.guestPayout45MinAmount || '0') || null,
          createPayoutPayments: item.createPayoutPayments,
          isVisible: item.isVisible,
          isExternal: item.isExternal,
        }
      : undefined,
    resetOptions: {
      keepDirtyValues: true,
      keepTouched: true,
      keepErrors: true,
    },
  });

  const onSubmit = async (values: z.infer<typeof Form>) => {
    if (!item || query.error) return;
    const result = await update({
      id,
      patch: {
        disciplines: [...new Set(values.disciplines)].toReversed(),
        since: values.since ? values.since.toISOString() : null,
        until: values.until ? values.until.toISOString() : null,
        memberPrice45Min: values.memberPrice
          ? { amount: values.memberPrice.toString(), currency: 'CZK' }
          : null,
        guestPrice45Min: values.guestPrice
          ? { amount: values.guestPrice.toString(), currency: 'CZK' }
          : null,
        memberPayout45Min: values.memberPayout
          ? { amount: values.memberPayout.toString(), currency: 'CZK' }
          : null,
        guestPayout45Min: values.guestPayout
          ? { amount: values.guestPayout.toString(), currency: 'CZK' }
          : null,
        createPayoutPayments: values.createPayoutPayments,
        isVisible: values.isVisible,
        isExternal: values.isExternal,
      },
    });
    if (result.error) {
      setError('root.server', { message: result.error.message });
      return;
    }
    onSuccess();
  };

  return (
    <form className="grid gap-2" onSubmit={handleSubmit(onSubmit)}>
      <DialogTitle>Upravit trenéra</DialogTitle>
      <FormError error={result.error || query.error} />
      {!query.fetching && !query.error && !item && <p>Záznam nebyl nalezen.</p>}

      <div className="prose prose-accent">
        <h4>
          Trenér {item?.person?.name} v klubu {item?.tenantName}
        </h4>
      </div>

      <Controller
        control={control}
        name="disciplines"
        render={({ field }) => (
          <FacetFilter
            inline
            label="Disciplíny"
            value={field.value ?? []}
            options={disciplineOptions}
            onChange={field.onChange}
          />
        )}
      />
      <DatePickerElement control={control} name="since" label="Trenér od" clearable />
      <DatePickerElement control={control} name="until" label="Trenér do" clearable />
      <div className="grid lg:grid-cols-2 gap-2">
        <TextFieldElement
          control={control}
          type="number"
          name="memberPrice"
          label="Cena pro členy (Kč/45min)"
        />
        <TextFieldElement
          control={control}
          type="number"
          name="guestPrice"
          label="Cena pro hosty (Kč/45min)"
        />
      </div>
      <CheckboxElement
        control={control}
        name="createPayoutPayments"
        label="Vyplácet na kreditní účet člena"
      />
      <div className="grid lg:grid-cols-2 gap-2">
        <TextFieldElement
          control={control}
          type="number"
          name="memberPayout"
          label="Vypláceno (členové, Kč/45min)"
        />
        <TextFieldElement
          control={control}
          type="number"
          name="guestPayout"
          label="Vypláceno (hosté, Kč/45min)"
        />
      </div>
      <div className="grid lg:grid-cols-2 gap-2">
        <CheckboxElement control={control} name="isVisible" value="1" label="Viditelný" />
        <CheckboxElement
          control={control}
          name="isExternal"
          value="1"
          label="Externí trenér"
        />
      </div>

      <div className="flex flex-wrap gap-4">
        <SubmitButton control={control} disabled={!item || !!query.error}>
          Uložit
        </SubmitButton>
      </div>
    </form>
  );
}

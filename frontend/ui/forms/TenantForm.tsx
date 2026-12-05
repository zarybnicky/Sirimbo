import {
  type TenantFeature,
  TenantFormOptionsDocument,
  UpdateTenantDocument,
} from '@/graphql/Tenant';
import { useAuth } from '@/lib/auth';
import { CheckboxField } from '@/ui/fields/checkbox';
import { checkboxInputCls } from '@/ui/style';
import { RichTextEditor } from '@/ui/fields/richtext';
import { ComboboxField } from '@/ui/fields/Combobox';
import { TextField } from '@/ui/fields/text';
import { DialogTitle } from '@/ui/dialog';
import { FormError, useFormResult } from '@/ui/form';
import { SubmitButton } from '@/ui/submit';
import { useMutation, useQuery } from 'urql';
import { z } from 'zod';
import { useForm } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';

const featureLabels = {
  PUBLIC_SITE: 'Veřejný web klubu',
  STARLET_IMPORT: 'Import ze Starletu',
} satisfies Record<TenantFeature, string>;

const Form = z.object({
  features: z.array(z.enum(Object.keys(featureLabels) as TenantFeature[])),
  enableRegistration: z.boolean(),
  lockEventsByDefault: z.boolean(),
  useTrainerInitials: z.boolean(),
  name: z.string().min(1, 'Název je povinný'),
  bankAccount: z.string(),
  description: z.string(),
  cstsId: z.string().nullable(),
  czIco: z.string(),
  czDic: z.string(),
  origins: z
    .string()
    .refine(
      (x) =>
        !x.trim() || x.split(',').every((host) => z.regexes.hostname.test(host.trim())),
    ),
  address: z
    .object({
      street: z.string().nullish(),
      conscriptionNumber: z.string().nullish(),
      orientationNumber: z.string().nullish(),
      district: z.string().nullish(),
      city: z.string().nullish(),
      region: z.string().nullish(),
      postalCode: z.string().nullish(),
    })
    .nullable(),
});

export function TenantForm({ tenantId }: { tenantId: string }) {
  const auth = useAuth();
  const [query] = useQuery({
    query: TenantFormOptionsDocument,
    variables: { tenantId },
  });
  const { onSuccess } = useFormResult();
  const [result, update] = useMutation(UpdateTenantDocument);

  const tenant = query.data?.tenant;
  const { control, handleSubmit, register } = useForm({
    resolver: zodResolver(Form),
    values: tenant
      ? {
          ...tenant,
          features: tenant.features.filter((x) => x !== null),
          cstsId: tenant.cstsId?.toString() ?? null,
          origins: tenant.origins.join(', '),
        }
      : undefined,
    resetOptions: {
      keepDirtyValues: true,
      keepTouched: true,
      keepErrors: true,
    },
  });

  const onSubmit = async (values: z.infer<typeof Form>) => {
    if (!tenant || query.error) return;
    const { origins, features, ...details } = values;
    const result = await update({
      id: tenantId,
      patch: {
        ...details,
        cstsId: values.cstsId ? Number(values.cstsId) : null,
        address: Object.values(values.address ?? {}).some(Boolean)
          ? values.address
          : null,
        ...(auth.isSystemAdmin && {
          features,
          origins: origins.trim()
            ? origins
                .split(',')
                .map((host) => host.trim().toLowerCase().replace(/\.$/, ''))
            : [],
        }),
      },
    });
    if (!result.error) onSuccess();
  };

  return (
    <form className="space-y-2" onSubmit={handleSubmit(onSubmit)}>
      <DialogTitle>Upravit klub</DialogTitle>
      <FormError error={result.error ?? query.error} />
      <TextField control={control} name="name" label="Název organizace" required />
      <ComboboxField
        control={control}
        name="cstsId"
        label="Klub ČSTS"
        options={query.data?.clubs?.nodes.map((club) => ({
          id: club.externalId,
          label: `${club.name} (${club.externalId})`,
        }))}
      />
      <TextField control={control} name="bankAccount" label="Číslo účtu" required />
      <RichTextEditor control={control} name="description" label="Základní informace" />
      <TextField
        control={control}
        name="origins"
        label="Domény (oddělené čárkou)"
        readOnly={!auth.isSystemAdmin}
      />
      <div className="grid gap-2 sm:grid-cols-2">
        <TextField control={control} name="czIco" label="IČO" />
        <TextField control={control} name="czDic" label="DIČ" />
      </div>
      <fieldset className="grid gap-2">
        <legend className="mb-2 font-semibold">Adresa klubu</legend>
        <div className="grid gap-2 sm:grid-cols-[2fr_1fr_1fr]">
          <TextField control={control} name="address.street" label="Ulice" />
          <TextField
            control={control}
            name="address.conscriptionNumber"
            label="Č. popisné"
          />
          <TextField
            control={control}
            name="address.orientationNumber"
            label="Č. orientační"
          />
        </div>
        <div className="grid gap-2 sm:grid-cols-2">
          <TextField control={control} name="address.district" label="Část města" />
          <TextField control={control} name="address.city" label="Město" />
          <TextField control={control} name="address.postalCode" label="PSČ" />
          <TextField control={control} name="address.region" label="Kraj" />
        </div>
      </fieldset>
      <fieldset>
        <legend className="font-semibold">Nastavení klubu</legend>
        <CheckboxField
          control={control}
          name="enableRegistration"
          label="Povolit přihlášky do klubu"
        />
        <CheckboxField
          control={control}
          name="lockEventsByDefault"
          label="Výchozí hodnota pro 'Zakázat přihlašování na akce'"
        />
        <CheckboxField
          control={control}
          name="useTrainerInitials"
          label="Používat iniciály trenérů v kalendáři"
        />
      </fieldset>
      {auth.isSystemAdmin && (
        <fieldset>
          <legend className="font-semibold">Funkce klubu</legend>
          {Object.entries(featureLabels).map(([feature, label]) => (
            <label key={feature} className="my-1 flex items-center gap-2 text-sm">
              <input
                type="checkbox"
                className={checkboxInputCls()}
                value={feature}
                {...register('features')}
              />
              {label}
            </label>
          ))}
        </fieldset>
      )}
      <SubmitButton control={control} disabled={!tenant || !!query.error} />
    </form>
  );
}

import {
  ConfirmMembershipApplicationDocument,
  CreateMembershipApplicationDocument,
  DeleteMembershipApplicationDocument,
  type MembershipApplicationFragment,
  UpdateMembershipApplicationDocument,
} from '@/graphql/MembershipApplication';
import { CohortListDocument } from '@/graphql/Cohorts';
import {
  RadioGroupField,
  VerticalCheckboxGroupField,
} from '@/ui/fields/RadioGroupField.tsx';
import { ComboboxField } from '@/ui/fields/Combobox';
import { CheckboxField } from '@/ui/fields/checkbox';
import { DateField } from '@/ui/fields/date';
import { TextField } from '@/ui/fields/text';
import { TextAreaField } from '@/ui/fields/textarea';
import { FederationIdField } from '@/ui/fields/FederationIdField.tsx';
import { FieldLabel, FormError, useFormResult } from '@/ui/form';
import { buttonCls } from '@/ui/style';
import { SubmitButton } from '@/ui/submit';
import { useAuth } from '@/lib/auth';
import { countryOptions } from '@/lib/countries';
import { parseCzechBirthNumber } from '@/lib/czechBirthNumber';
import * as Collapsible from '@radix-ui/react-collapsible';
import { Check, ChevronDown, Trash2, X } from 'lucide-react';
import React from 'react';
import { useMutation, useQuery } from 'urql';
import { z } from 'zod';
import { useForm, useWatch } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';
import { sanitizeUnicode } from '@/lib/sanitize';

const ApplicationForm = z.object({
  prefixTitle: z.string().prefault('').overwrite(sanitizeUnicode),
  firstName: z
    .string({ error: 'Zadejte jméno' })
    .min(1, 'Zadejte jméno')
    .overwrite(sanitizeUnicode),
  lastName: z
    .string({ error: 'Zadejte příjmení' })
    .min(1, 'Zadejte příjmení')
    .overwrite(sanitizeUnicode),
  suffixTitle: z.string().prefault('').overwrite(sanitizeUnicode),
  gender: z.enum(['MAN', 'WOMAN', 'UNSPECIFIED'], { error: 'Vyberte pohlaví' }),
  birthDate: z.string().nullish(),
  email: z.email({ error: 'Zadejte platný e-mail' }),
  phone: z.string().min(9).max(14),
  cstsId: z.number().int().positive().nullable().optional(),
  wdsfId: z.number().int().positive().nullable().optional(),
  taxIdentificationNumber: z
    .string()
    .regex(/^(?:\d{9,10})?$/, 'Neplatné rodné číslo')
    .nullish(),
  nationality: z.string().min(1, 'Vyberte národnost'),
  note: z.string().prefault(''),
});

const Form = ApplicationForm.extend({
  isMember: z.boolean(),
  isTrainer: z.boolean(),
  isAdmin: z.boolean(),
  joinDate: z.iso.datetime(),
  cohortIds: z.array(z.string()),
});

export const MembershipApplicationForm = React.memo(function MembershipApplicationForm({
  data,
  onCreate,
  onRemove,
}: {
  data?: MembershipApplicationFragment;
  onCreate?: (id: string) => void;
  onRemove?: () => void;
}) {
  const { onSuccess } = useFormResult();
  const auth = useAuth();
  const { control, handleSubmit, getValues, setValue, setError } = useForm({
    resolver: zodResolver(Form),
    defaultValues: {
      ...(data
        ? ApplicationForm.partial().parse({
            ...data,
            email: data.email ?? '',
            phone: data.phone ?? undefined,
          })
        : { email: auth.email ?? '', note: '' }),
      isMember: true,
      isTrainer: false,
      isAdmin: false,
      joinDate: new Date().toISOString(),
      cohortIds: [],
    },
  });

  const fillBirthDate = () => {
    if (getValues('birthDate')) return;
    const birthDate = parseCzechBirthNumber(getValues('taxIdentificationNumber'));
    if (birthDate) setValue('birthDate', birthDate, { shouldDirty: true });
  };
  const [createResult, create] = useMutation(CreateMembershipApplicationDocument);
  const [updateResult, update] = useMutation(UpdateMembershipApplicationDocument);
  const [confirmResult, confirm] = useMutation(ConfirmMembershipApplicationDocument);
  const [deleteResult, del] = useMutation(DeleteMembershipApplicationDocument);
  const [{ data: cohorts }] = useQuery({
    query: CohortListDocument,
    variables: { archived: false },
    pause: !data || !auth.isAdmin,
  });
  const cohortOptions = React.useMemo(
    () =>
      cohorts?.cohortsList?.map((cohort) => ({ id: cohort.id, label: cohort.name })) ??
      [],
    [cohorts],
  );
  const selectedCohortCount = useWatch({ control, name: 'cohortIds' })?.length ?? 0;
  const [cohortPickerOpen, setCohortPickerOpen] = React.useState(false);

  const onSubmit = async (values: z.infer<typeof Form>) => {
    if (!auth.userId) return;
    const application = ApplicationForm.parse(values);

    let result;
    let createdId: string | undefined;
    if (data) {
      result = await update({ id: data.id, patch: application });
    } else {
      result = await create({
        input: {
          membershipApplication: {
            ...application,
            createdBy: auth.userId,
          },
        },
      });
      createdId = result.data?.createMembershipApplication?.membershipApplication?.id;
    }
    if (!result.error) {
      onSuccess();
      if (createdId) onCreate?.(createdId);
    }
  };

  const onConfirm = async (values: z.infer<typeof Form>) => {
    if (!data) return;
    if (!values.isMember && !values.isTrainer && !values.isAdmin) {
      setError('isMember', { message: 'Vyberte alespoň jednu roli v klubu.' });
      return;
    }

    const application = ApplicationForm.parse(values);
    const updateResult = await update({ id: data.id, patch: application });
    if (updateResult.error) return;

    const result = await confirm({
      input: {
        applicationId: data.id,
        isMember: values.isMember,
        isTrainer: values.isTrainer,
        isAdmin: values.isAdmin,
        joinDate: values.joinDate,
        cohortIds: values.cohortIds,
      },
    });
    if (!result.error) {
      onSuccess();
      onRemove?.();
    }
  };

  const onDelete = async () => {
    if (!data) return;
    const result = await del({ input: { id: data.id } });
    if (!result.error) {
      onSuccess();
      onRemove?.();
    }
  };

  const onReject = async () => {
    if (!data) return;

    const result = await update({
      id: data.id,
      patch: { note: getValues('note'), status: 'REJECTED' },
    });
    if (!result.error) {
      onSuccess();
      onRemove?.();
    }
  };

  return (
    <form onSubmit={handleSubmit(onSubmit)}>
      <fieldset className="grid lg:grid-cols-2 gap-2">
        <FormError
          error={
            createResult.error ||
            updateResult.error ||
            confirmResult.error ||
            deleteResult.error
          }
        />

        <TextField control={control} name="prefixTitle" label="Titul před jménem" />
        <TextField control={control} name="suffixTitle" label="Titul za jménem" />
        <TextField control={control} name="firstName" label="Jméno" required autoFocus />
        <TextField control={control} name="lastName" label="Příjmení" required />

        <TextField
          control={control}
          name="email"
          type="email"
          label="E-mail"
          autoComplete="email"
          required
        />
        <TextField
          control={control}
          name="phone"
          type="tel"
          label="Telefon"
          autoComplete="tel"
          required
        />

        <DateField
          control={control}
          label="Datum narození"
          name="birthDate"
          valueMode="date"
        />
        <TextField
          control={control}
          name="taxIdentificationNumber"
          label="Rodné číslo"
          placeholder="1111119999"
          inputMode="numeric"
          onBlur={fillBirthDate}
        />

        <div className="col-full">
          <RadioGroupField
            control={control}
            name="gender"
            options={[
              { id: 'MAN', label: 'Muž' },
              { id: 'WOMAN', label: 'Žena' },
            ]}
          />
        </div>

        <div className="col-full">
          <ComboboxField
            control={control}
            label="Národnost"
            name="nationality"
            placeholder="vyberte národnost"
            options={countryOptions}
          />
        </div>

        <div className="col-full">
          <TextAreaField control={control} name="note" label="Poznámka k přihlášce" />
        </div>

        {data && auth.isAdmin && (
          <div className="col-full grid gap-2 border-t border-neutral-6 pt-3 lg:grid-cols-2">
            <FederationIdField
              control={control}
              name="cstsId"
              federation="csts"
              label="ČSTS IDT"
            />
            <FederationIdField
              control={control}
              name="wdsfId"
              federation="wdsf"
              label="WDSF MIN"
              placeholder="10000000"
            />

            <div>
              <CheckboxField control={control} name="isMember" label="Člen klubu" />
              <CheckboxField control={control} name="isTrainer" label="Trenér" />
              <CheckboxField control={control} name="isAdmin" label="Správce" />
            </div>

            <div className="grid gap-2">
              <DateField
                control={control}
                name="joinDate"
                label="Datum vstupu do klubu"
              />

              <Collapsible.Root
                open={cohortPickerOpen}
                onOpenChange={setCohortPickerOpen}
              >
                <div className="flex items-center justify-between gap-2">
                  <FieldLabel htmlFor="cohortIds">Tréninkové skupiny</FieldLabel>
                  <Collapsible.Trigger asChild>
                    <button
                      type="button"
                      className={`${buttonCls({ size: 'xs', variant: 'outline' })} gap-1`}
                    >
                      <span>
                        {cohortPickerOpen
                          ? 'Skrýt'
                          : selectedCohortCount > 0
                            ? `Vybráno ${selectedCohortCount}`
                            : 'Zobrazit'}
                      </span>
                      <ChevronDown
                        className={`transition-transform ${cohortPickerOpen ? 'rotate-180' : ''}`}
                      />
                    </button>
                  </Collapsible.Trigger>
                </div>
                <Collapsible.Content
                  forceMount
                  className="[&[data-state=closed]>div]:hidden"
                >
                  <VerticalCheckboxGroupField
                    control={control}
                    name="cohortIds"
                    options={cohortOptions}
                    className="mt-2"
                  />
                </Collapsible.Content>
              </Collapsible.Root>
            </div>
          </div>
        )}
      </fieldset>

      <div className="col-full flex flex-wrap justify-between gap-3 pt-2">
        <div className="flex gap-2">
          {data && auth.isAdmin && (
            <button
              className={buttonCls()}
              type="button"
              onClick={handleSubmit(onConfirm)}
            >
              <Check />
              Potvrdit
            </button>
          )}

          <SubmitButton
            control={control}
            variant={data && auth.isAdmin ? 'outline' : undefined}
          >
            {data ? 'Uložit' : 'Odeslat přihlášku'}
          </SubmitButton>
        </div>

        {data && auth.isAdmin ? (
          <button
            type="button"
            onClick={onReject}
            className={buttonCls({ variant: 'outline' })}
          >
            <X />
            Zamítnout
          </button>
        ) : data ? (
          <button
            type="button"
            onClick={onDelete}
            className={buttonCls({ variant: 'outline' })}
          >
            <Trash2 />
            Smazat přihlášku
          </button>
        ) : null}
      </div>
    </form>
  );
});

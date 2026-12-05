'use client';

import { SubmitFormDocument } from '@/graphql/Crm';
import { RadioGroup } from '@/ui/fields/RadioGroup';
import { CheckboxField } from '@/ui/fields/checkbox';
import { DateField } from '@/ui/fields/date';
import { TextField } from '@/ui/fields/text';
import { TextAreaField } from '@/ui/fields/textarea';
import { FormError } from '@/ui/form';
import { SubmitButton } from '@/ui/submit';
import { toast } from 'react-toastify';
import { useMutation } from 'urql';
import { z } from 'zod';
import { cardCls } from '../style';
import { useForm } from 'react-hook-form';
import { zodResolver } from '@hookform/resolvers/zod';

const Form = z.object({
  date: z.date({ error: 'Zadejte termín' }),
  time: z.string().min(1, 'Zadejte čas'),
  location: z.string().min(1, 'Zadejte místo'),
  event: z.string().min(1, 'Zadejte název akce'),
  exhibition: z.string().nullish(),
  phone: z.string().min(1, 'Zadejte telefon'),
  email: z.email({ error: 'Zadejte platný e-mail' }),
  notes: z.string().nullish(),
  op: z.boolean().refine((x) => x, 'Potvrďte souhlas se zpracováním osobních údajů'),
});

export function ExhibitionRequestForm() {
  const [result, submit] = useMutation(SubmitFormDocument);
  const { control, handleSubmit } = useForm({
    resolver: zodResolver(Form),
  });

  const onSubmit = async ({ op: _, ...data }: z.infer<typeof Form>) => {
    if (typeof fbq !== 'undefined') {
      fbq('track', 'SubmitApplication');
    }
    const url = window.location.toString();
    const result = await submit({
      type: 'Zájemce o vystoupení',
      data,
      url,
    });
    if (!result.error) toast.success('Brzy se vám ozveme!');
  };

  return (
    <div className={cardCls()}>
      <form className="space-y-2" onSubmit={handleSubmit(onSubmit)}>
        <h4 className="text-xl font-bold mb-2 col-full">
          Nezávazná poptávka tanečního vystoupení
        </h4>

        <div className="grid md:grid-cols-2 gap-2">
          <div>
            <DateField control={control} name="date" label="Termín" />
            <RadioGroup
              control={control}
              label="Typ vystoupení"
              name="exhibition"
              options={[
                { value: 'Standardní tance', label: 'Standardní tance' },
                { value: 'Latinskoamerické tance', label: 'Latinskoamerické tance' },
                { value: 'Obě disciplíny', label: 'Obě disciplíny' },
                { value: 'Nevím', label: 'Nevím' },
                { value: 'Jiné', label: 'Jiné (doplňte v poznámce)' },
              ]}
            />
          </div>

          <div>
            <TextField control={control} name="time" label="Čas" type="time" required />
            <TextField control={control} name="location" label="Místo" required />
            <TextField control={control} name="event" label="Název akce" required />
            <TextField
              control={control}
              name="phone"
              label="Telefon"
              type="tel"
              autoComplete="tel"
              required
            />

            <TextField
              control={control}
              name="email"
              label="E-mail"
              type="email"
              autoComplete="email"
              required
            />

            <TextAreaField control={control} name="notes" label="Poznámky" />
          </div>
        </div>

        <CheckboxField
          className="pt-4"
          control={control}
          name="op"
          value="agreed"
          required
          label={
            <>
              Souhlasím se{' '}
              <a
                className="text-accent-10"
                target="_blank"
                rel="noreferrer"
                href="/ochrana-osobnich-udaju"
              >
                zpracováním osobních údajů
              </a>
            </>
          }
        />

        <p className="py-2 prose prose-accent">
          Ozveme se Vám co nejdříve. V případě potřeby volejte{' '}
          <a href="tel:+420737545525">737 545 525</a>.
        </p>

        <FormError error={result.error} />
        <SubmitButton control={control}>Odeslat</SubmitButton>
      </form>
    </div>
  );
}

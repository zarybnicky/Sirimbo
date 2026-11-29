'use client';

import { useState } from 'react';
import { useForm } from 'react-hook-form';
import { useMutation, type TypedDocumentNode } from 'urql';
import { Check, LoaderCircle, Pencil, X } from 'lucide-react';
import { FormError } from '@/ui/form';

type TextField<Patch> = {
  [Key in keyof Patch]-?: string | null extends Patch[Key]
    ? Exclude<Patch[Key], string | null | undefined> extends never ? Key : never
    : never;
}[keyof Patch];

export function EditableText<Result, Patch extends object>({
  mutation,
  id,
  field,
  value,
  editable = false,
  placeholder = 'Neuvedeno',
  trim = false,
  keepEmptyString = false,
}: {
  mutation: TypedDocumentNode<Result, { id: string; patch: Patch }>;
  id: string;
  field: TextField<NoInfer<Patch>>;
  value: string | null;
  editable?: boolean;
  placeholder?: string;
  trim?: boolean;
  keepEmptyString?: boolean;
}) {
  const [{ fetching: saving, error }, update] = useMutation(mutation);
  const [editing, setEditing] = useState(false);
  const { register, handleSubmit, reset, formState: { isSubmitted } } = useForm({
    defaultValues: { value: value ?? '' },
  });
  const [saved, setSaved] = useState({ id, field, original: value, value });
  // Server Component props need not refresh after a successful mutation.
  if (saved.id !== id || saved.field !== field || saved.original !== value) {
    if (saved.id !== id || saved.field !== field) {
      setEditing(false);
    }
    setSaved({ id, field, original: value, value });
  }
  const save = handleSubmit(async ({ value: draft }) => {
    if (saving) return;
    const nextValue = (trim ? draft.trim() : draft) || (keepEmptyString ? '' : null);
    if (nextValue === saved.value) {
      setEditing(false);
      return;
    }
    const result = await update({ id, patch: { [field]: nextValue } as Patch });
    if (!result.error) {
      setSaved({ id, field, original: value, value: nextValue });
      setEditing(false);
    }
  });

  if (editing && editable) {
    return (
      <form
        className="inline-flex max-w-full flex-wrap items-center gap-2"
        onSubmit={save}
        onReset={() => setEditing(false)}
      >
        <input
          {...register('value')}
          type="text"
          readOnly={saving}
          className="field-sizing-content min-w-[4ch] max-w-full rounded border-0 bg-neutral-2 p-0 [font:inherit] text-inherit outline outline-neutral-7 focus:outline-accent-8 focus:ring-0"
          autoFocus
          onKeyDown={(event) => {
            if (event.nativeEvent.isComposing || saving) return;
            if (event.key === 'Escape') {
              event.preventDefault();
              setEditing(false);
            }
          }}
        />
        <span className="flex items-center gap-1">
          <button
            type="submit"
            disabled={saving}
            className="flex size-8 items-center justify-center rounded text-accent-11 hover:bg-accent-4 focus-visible:outline-2 focus-visible:outline-accent-8 disabled:opacity-50"
          >
            {saving ? <LoaderCircle className="size-4 animate-spin" /> : <Check className="size-4" />}
          </button>
          <button
            type="reset"
            disabled={saving}
            className="flex size-8 items-center justify-center rounded text-neutral-11 hover:bg-neutral-4 focus-visible:outline-2 focus-visible:outline-accent-8 disabled:opacity-50"
          >
            <X className="size-4" />
          </button>
        </span>
        {isSubmitted && error && <div className="basis-full text-sm font-normal tracking-normal"><FormError error={error} /></div>}
      </form>
    );
  }

  return (
    <span className="inline-grid max-w-full grid-cols-[minmax(0,1fr)_auto] items-center gap-2">
      <span>{saved.value || placeholder}</span>
      {editable && (
        <button
          type="button"
          className="flex size-8 items-center justify-center rounded-md text-neutral-10 hover:bg-accent-3 hover:text-accent-11 focus-visible:outline-2 focus-visible:outline-accent-8"
          onClick={() => {
            reset({ value: saved.value ?? '' });
            setEditing(true);
          }}
        >
          <Pencil className="size-4" />
        </button>
      )}
    </span>
  );
}

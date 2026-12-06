'use client';

import { Check, LoaderCircle, Pencil, X } from 'lucide-react';
import { useState, type ReactNode } from 'react';
import { useForm } from 'react-hook-form';
import { useMutation, type TypedDocumentNode } from 'urql';
import { RichTextEditor } from '@/ui/fields/richtext';
import { FormError } from '@/ui/form';
import { RichTextView } from '@/ui/RichTextView';

type TextField<Patch> = {
  [Key in keyof Patch]-?: string | null extends Patch[Key]
    ? Exclude<Patch[Key], string | null | undefined> extends never ? Key : never
    : never;
}[keyof Patch];

export function EditableTextArea<Result, Patch extends object>({
  heading,
  mutation,
  id,
  field,
  value,
  className,
  editable = false,
  placeholder = 'Neuvedeno',
  keepEmptyString = false,
}: {
  heading: ReactNode;
  mutation: TypedDocumentNode<Result, { id: string; patch: Patch }>;
  id: string;
  field: TextField<NoInfer<Patch>>;
  value: string | null;
  className?: string;
  editable?: boolean;
  placeholder?: string;
  keepEmptyString?: boolean;
}) {
  const [{ fetching: saving, error }, update] = useMutation(mutation);
  const [editing, setEditing] = useState(false);
  const { control, handleSubmit, reset, formState: { isSubmitted } } = useForm({
    defaultValues: { value: value ?? '' },
  });
  const [saved, setSaved] = useState({ id, field, original: value, value });

  // Keep the saved HTML visible when the caller supplied it from a Server Component.
  if (saved.id !== id || saved.field !== field || saved.original !== value) {
    if (saved.id !== id || saved.field !== field) setEditing(false);
    setSaved({ id, field, original: value, value });
  }

  const save = handleSubmit(async ({ value: html }) => {
    if (saving) return;
    const nextValue = html || (keepEmptyString ? '' : null);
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
      <form className={className} onSubmit={save} onReset={() => setEditing(false)}>
        <header className="mb-1 flex flex-wrap items-center gap-2">
          {heading}
          <div className="flex items-center gap-1">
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
          </div>
        </header>
        <RichTextEditor control={control} name="value" readOnly={saving} />
        {isSubmitted && <FormError error={error} />}
      </form>
    );
  }

  const hasContent = Boolean(saved.value?.trim()) && saved.value !== '[]';
  if (!editable && !hasContent) return null;

  return (
    <section className={className}>
      <header className="mb-1 flex flex-wrap items-center gap-2">
        {heading}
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
      </header>
      {hasContent ? (
        <RichTextView value={saved.value} />
      ) : placeholder ? (
        <p className="text-sm text-neutral-10">{placeholder}</p>
      ) : null}
    </section>
  );
}

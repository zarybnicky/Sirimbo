'use client';

import { useState, useRef } from 'react';
import { useMutation, type TypedDocumentNode } from 'urql';
import { Dialog, DialogContent, DialogTitle, DialogTrigger } from '@/ui/dialog';
import { ImageLibraryDialog, uploadFile } from '@/ui/forms/FilePicker';
import { FormError } from '@/ui/form';
import { buttonCls } from '@/ui/style';
import Image from '@/ui/Image';
import { cn } from '@/lib/cn';
import { FolderOpen, ImageIcon, Pencil, Trash2, Upload } from 'lucide-react';

type ImageValue = { id: string; url: string };
type ImageField<Patch> = {
  [Key in keyof Patch]-?: string | null extends Patch[Key]
    ? Exclude<Patch[Key], string | null | undefined> extends never ? Key : never
    : never;
}[keyof Patch];

export function EditableImage<Result, Patch extends object>({
  mutation,
  id,
  field,
  value,
  editable = false,
  className = 'max-h-28 max-w-28 sm:max-h-32 sm:max-w-40',
  sizes = '160px',
}: {
  mutation: TypedDocumentNode<Result, { id: string; patch: Patch }>;
  id: string;
  field: ImageField<NoInfer<Patch>>;
  value?: ImageValue | null;
  editable?: boolean;
  className?: string;
  sizes?: string;
}) {
  const [{ fetching: saving }, update] = useMutation(mutation);
  const [draft, setDraft] = useState<ImageValue | null>();
  const [libraryOpen, setLibraryOpen] = useState(false);
  const [uploading, setUploading] = useState(false);
  const [error, setError] = useState<Error>();
  const input = useRef<HTMLInputElement>(null);
  const [saved, setSaved] = useState({ id, field, original: value, value });
  // Keep successful edits visible when the initial value came from a Server Component.
  if (
    saved.id !== id || saved.field !== field ||
    saved.original?.id !== value?.id || saved.original?.url !== value?.url
  ) {
    if (saved.id !== id || saved.field !== field) setDraft(undefined);
    setSaved({ id, field, original: value, value });
  }
  const image = saved.value;
  const src = image?.url;
  const save = async (event: React.FormEvent<HTMLFormElement>) => {
    event.preventDefault();
    if (saving || uploading) return;
    setError(undefined);
    try {
      const patch = { [field]: draft?.id ?? null } as Patch;
      const result = await update({ id, patch });
      if (result.error) throw result.error;
      setSaved({ id, field, original: value, value: draft ?? null });
      setDraft(undefined);
    } catch (error) {
      setError(
        error instanceof Error ? error : new Error('Změnu se nepodařilo uložit.'),
      );
    }
  };

  const upload = async (event: React.ChangeEvent<HTMLInputElement>) => {
    const source = event.currentTarget.files?.[0];
    event.currentTarget.value = '';
    if (!source) return;
    setUploading(true);
    setError(undefined);
    try {
      setDraft(await uploadFile(source));
    } catch {
      setError(new Error('Fotografii se nepodařilo nahrát.'));
    } finally {
      setUploading(false);
    }
  };

  if (!src && !editable) return null;
  return (
    <Dialog
      open={draft !== undefined}
      onOpenChange={(open) => {
        if (saving || uploading) return;
        setError(undefined);
        setDraft(open ? image ?? null : undefined);
      }}
    >
      <div className="relative w-fit max-w-full shrink-0">
        {src ? (
          <a
            href={src}
            target="_blank"
            rel="noreferrer"
            className="block overflow-hidden rounded-md"
          >
            <Image
              src={src}
              alt=""
              width={160}
              height={160}
              sizes={sizes}
              className={cn('size-auto', className)}
            />
          </a>
        ) : (
          <div className="flex size-20 items-center justify-center rounded-md bg-neutral-3 text-neutral-9">
            <ImageIcon className="size-7" />
          </div>
        )}
        {editable && (
          <DialogTrigger.Plain asChild>
            <button
              type="button"
              title="Změnit fotografii"
              className="absolute -right-1 -bottom-1 flex size-7 items-center justify-center rounded-full bg-neutral-1 text-neutral-12 shadow-md hover:bg-neutral-4 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-accent-8"
            >
              <Pencil className="size-3.5" />
            </button>
          </DialogTrigger.Plain>
        )}
      </div>
      <DialogContent className="sm:max-w-md">
        <DialogTitle>Fotografie</DialogTitle>
        <form
          className="space-y-4"
          onSubmit={save}
        >
          <div className="relative flex h-64 items-center justify-center">
            {draft ? (
              <Image
                src={draft.url}
                alt="Náhled fotografie"
                fill
                sizes="400px"
                className="object-contain"
              />
            ) : (
              <ImageIcon className="size-12 text-neutral-8" aria-hidden="true" />
            )}
          </div>

          <fieldset
            disabled={uploading || saving}
            className="flex flex-wrap justify-center gap-2"
          >
            <button
              type="button"
              className={buttonCls({ variant: 'outline', size: 'sm' })}
              onClick={() => input.current?.click()}
            >
              <Upload />
              {uploading ? 'Nahrávám…' : 'Nahrát'}
            </button>
            <input
              ref={input}
              hidden
              type="file"
              accept="image/*"
              onChange={upload}
            />
            <button
              type="button"
              className={buttonCls({ variant: 'outline', size: 'sm' })}
              onClick={() => setLibraryOpen(true)}
            >
              <FolderOpen />Z knihovny
            </button>
            {draft && (
              <button
                type="button"
                className={buttonCls({ variant: 'outline', size: 'sm' })}
                onClick={() => setDraft(null)}
              >
                <Trash2 />
                Odebrat
              </button>
            )}
          </fieldset>

          <FormError error={error} />
          <div className="flex justify-end gap-2">
            <button
              type="button"
              className={buttonCls({ variant: 'outline' })}
              disabled={saving || uploading}
              onClick={() => setDraft(undefined)}
            >
              Zrušit
            </button>
            <button
              type="submit"
              className={buttonCls()}
              disabled={uploading || saving || (draft?.id ?? null) === (image?.id ?? null)}
            >
              {saving ? 'Ukládám…' : 'Uložit'}
            </button>
          </div>
        </form>

        {libraryOpen && (
          <ImageLibraryDialog
            open
            onOpenChange={setLibraryOpen}
            onSelect={setDraft}
          />
        )}
      </DialogContent>
    </Dialog>
  );
}

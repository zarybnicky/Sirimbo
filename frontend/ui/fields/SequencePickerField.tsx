import { FieldHelper } from '@/ui/form';
import { buttonCls } from '@/ui/style';
import { ChevronDown, X } from 'lucide-react';
import { useState } from 'react';
import { Popover, PopoverContent, PopoverTrigger } from '@/ui/popover';
import {
  useController,
  type Control,
  type FieldPathByValue,
  type FieldValues,
} from 'react-hook-form';

export type PickerOption = { value: string; label: string };

type Props<T extends FieldValues, Output extends FieldValues> = {
  name: FieldPathByValue<T, string[] | null | undefined>;
  control: Control<T, unknown, Output>;
  options: PickerOption[];
  emptyText?: string;
  disabled?: boolean;
  className?: string;
};

export function SequencePickerField<
  T extends FieldValues,
  Output extends FieldValues = T,
>({ name, control, options, emptyText = '—', disabled, className }: Props<T, Output>) {
  const {
    field: { ref, ...field },
    fieldState,
  } = useController({ name, control, disabled });
  const [open, setOpen] = useState(false);
  const value: string[] = field.value ?? [];

  const labels = new Map(options.map((option) => [option.value, option.label]));

  return (
    <div className={className}>
      <Popover
        open={open}
        onOpenChange={(nextOpen) => {
          setOpen(nextOpen);
          if (!nextOpen) field.onBlur();
        }}
      >
        <PopoverTrigger asChild disabled={field.disabled}>
          <button
            type="button"
            ref={ref}
            name={field.name}
            onBlur={() => {
              if (!open) field.onBlur();
            }}
            className={buttonCls({ variant: 'outline', size: 'sm' })}
          >
            <span className="flex flex-wrap divide-x divide-accent-7">
              {value.length === 0 && <span className="opacity-60">{emptyText}</span>}
              {value.map((v, i) => (
                <span key={`${v}-${i}`} className="px-2 first:pl-0 last:pr-0">
                  {labels.get(v) ?? v}
                </span>
              ))}
            </span>
            <ChevronDown />
          </button>
        </PopoverTrigger>

        <PopoverContent
          align="start"
          sideOffset={6}
          collisionPadding={8}
          showClose={false}
          className="max-w-[calc(100vw-1rem)]"
        >
          <div className="flex flex-wrap gap-1.5">
            {options.map((o) => (
              <button
                key={o.value}
                type="button"
                onClick={() => {
                  field.onBlur();
                  field.onChange([...value, o.value]);
                }}
                disabled={field.disabled}
                className={buttonCls({ variant: 'outline', size: 'sm' })}
              >
                {o.label}
              </button>
            ))}
          </div>

          <ol className="mt-3 space-y-0.5 border-t border-neutral-4 pt-2">
            {value.map((v, i) => (
              <li
                key={`${v}-${i}`}
                className="flex items-center gap-2 rounded px-1.5 py-1 text-sm"
              >
                <span className="w-4 text-right tabular-nums text-neutral-11">
                  {i + 1}.
                </span>
                <span className="flex-1">{labels.get(v) ?? v}</span>
                <button
                  type="button"
                  onClick={() => {
                    field.onBlur();
                    field.onChange(value.filter((_, idx) => i !== idx));
                  }}
                  disabled={field.disabled}
                  className={buttonCls({
                    variant: 'outline',
                    size: 'sm',
                    className: 'size-6 p-0',
                  })}
                >
                  <X />
                </button>
              </li>
            ))}
          </ol>
          {value.length === 0 && (
            <div className="text-neutral-10 text-sm">Nevyplněno</div>
          )}
        </PopoverContent>
      </Popover>
      <FieldHelper error={fieldState.error} />
    </div>
  );
}

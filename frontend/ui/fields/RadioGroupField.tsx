import React from 'react';
import {
  type Control,
  type FieldValues,
  type Path,
  useController,
} from 'react-hook-form';
import { FieldHelper, FieldLabel } from '@/ui/form';
import { CheckCircle, Circle } from 'lucide-react';
import { cn } from '@/lib/cn';
import { buttonCls, buttonGroupCls } from '@/ui/style';

type Extras = {
  className?: string;
  label?: React.ReactNode;
  helperText?: React.ReactNode;
};

type RadioGroupItem = {
  id: string;
  disabled?: boolean;
} & ({ label: React.ReactNode } | { name: string });

const itemLabel = (item: RadioGroupItem) => ('label' in item ? item.label : item.name);

export function RadioGroup({
  name,
  value,
  options,
  onValueChange,
  onBlur,
  className,
  layout = 'joined',
}: {
  name?: string;
  value: string;
  options: RadioGroupItem[];
  onValueChange: (value: string) => void;
  onBlur?: React.FocusEventHandler<HTMLInputElement>;
  className?: string;
  layout?: 'joined' | 'wrap';
}) {
  const inputName = React.useId();
  return (
    <div className={buttonGroupCls({ layout, className })}>
      {options.map((item) => (
        <label
          key={item.id}
          className={buttonCls({
            variant: value === item.id ? 'primary' : 'outline',
            size: 'sm',
            className: 'cursor-pointer',
          })}
        >
          <input
            className="sr-only"
            type="radio"
            name={name ?? inputName}
            value={item.id}
            checked={value === item.id}
            disabled={item.disabled}
            onBlur={onBlur}
            onChange={() => onValueChange(item.id)}
          />
          {itemLabel(item)}
        </label>
      ))}
    </div>
  );
}

type RadioGroupFieldProps<T extends FieldValues> = {
  name: Path<T>;
  control?: Control<T>;
  options: RadioGroupItem[];
} & Extras;

export function RadioGroupField<T extends FieldValues>({
  name,
  control,
  options,
  className,
  helperText,
  label,
}: RadioGroupFieldProps<T>) {
  const { field, fieldState } = useController<T>({ name, control });

  return (
    <div className={cn('relative', className)}>
      <FieldLabel htmlFor={name}>{label}</FieldLabel>
      <RadioGroup
        name={field.name}
        value={field.value}
        options={options}
        onBlur={field.onBlur}
        onValueChange={field.onChange}
      />
      <FieldHelper error={fieldState.error} helperText={helperText} />
    </div>
  );
}

export function VerticalCheckboxGroupField<T extends FieldValues>({
  name,
  control,
  options,
  className,
  helperText,
  label,
}: RadioGroupFieldProps<T>) {
  const { field, fieldState } = useController<T>({ name, control });
  const selectedValues = Array.isArray(field.value) ? (field.value as string[]) : [];

  const handleChange = (id: string, checked: boolean) => {
    const currentValues = Array.isArray(field.value) ? (field.value as string[]) : [];
    if (checked) {
      field.onChange([...new Set([...currentValues, id])]);
      return;
    }
    field.onChange(currentValues.filter((x) => x !== id));
  };

  return (
    <div className={cn('relative', className)}>
      <FieldLabel htmlFor={name}>{label}</FieldLabel>
      <div className="flex flex-col rounded-xl shadow-md">
        {options.map((item, index) => (
          <label key={item.id} className="relative block">
            <input
              className="peer sr-only"
              type="checkbox"
              name={field.name}
              value={item.id}
              checked={selectedValues.includes(item.id)}
              disabled={item.disabled}
              onBlur={field.onBlur}
              onChange={(event) => handleChange(item.id, event.currentTarget.checked)}
            />
            <Circle className="pointer-events-none absolute left-2 top-1/2 z-10 size-4 -translate-y-1/2 text-accent-11 peer-checked:hidden peer-disabled:text-neutral-11" />
            <CheckCircle className="pointer-events-none absolute left-2 top-1/2 z-10 hidden size-4 -translate-y-1/2 text-accent-11 peer-checked:block peer-disabled:peer-checked:text-white" />
            <span
              className={cn(
                'block w-full cursor-pointer bg-neutral-1 py-2 pl-8 pr-2.5 text-sm text-accent-11',
                'border-x border-t border-accent-7',
                'peer-checked:bg-accent-3 peer-checked:text-accent-12',
                'peer-focus-visible:relative peer-focus-visible:z-30 peer-focus-visible:ring-3 peer-focus-visible:ring-accent-10',
                'peer-disabled:cursor-not-allowed peer-disabled:border-neutral-6 peer-disabled:text-neutral-11',
                'peer-disabled:peer-checked:border-neutral-10 peer-disabled:peer-checked:bg-neutral-9',
                index === 0 && 'rounded-t-xl',
                index === options.length - 1 && 'rounded-b-xl border-b',
              )}
            >
              {itemLabel(item)}
            </span>
          </label>
        ))}
      </div>
      <FieldHelper error={fieldState.error} helperText={helperText} />
    </div>
  );
}

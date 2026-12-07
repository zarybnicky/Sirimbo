import { Check, ChevronDown, ChevronsDown, Info, Search, XCircle } from 'lucide-react';
import * as Popover from '@radix-ui/react-popover';
import { Command } from 'cmdk';
import {
  type Control,
  type FieldValues,
  type Path,
  useController,
} from 'react-hook-form';
import React from 'react';
import { FieldHelper, FieldLabel } from '@/ui/form';
import { cn } from '@/lib/cn';
import { buttonCls, inputCls, inputGroupCls } from '@/ui/style';
import { rankItem } from '@tanstack/match-sorter-utils';

type Item = {
  id: string | null;
  shortLabel?: string;
  count?: number;
  disabled?: boolean;
} & ({ label: string } | { name: string; label?: undefined });

const itemLabel = (item: Item) => (item.label === undefined ? item.name : item.label);

type ComboboxProps = {
  value: string | null | undefined;
  onChange: (value: string | null | undefined) => void;
  onBlur?: () => void;
  options?: Item[];
  placeholder?: string;
  className?: string;
  label?: React.ReactNode;
  inline?: boolean;
  searchable?: boolean;
  disabled?: boolean;
} & Omit<Popover.PopoverContentProps, 'onChange' | 'onBlur'>;

type ComboboxFieldProps<T extends FieldValues> = {
  name: Path<T>;
  control?: Control<T>;
  helperText?: React.ReactNode;
} & Omit<ComboboxProps, 'value' | 'onChange' | 'onBlur'>;

export function ComboboxField<T extends FieldValues>({
  name,
  control,
  options = [],
  label,
  placeholder,
  helperText,
  ...props
}: ComboboxFieldProps<T>) {
  const { field, fieldState } = useController<T>({ name, control });
  return (
    <>
      <Combobox
        value={field.value}
        onChange={field.onChange}
        onBlur={field.onBlur}
        options={options}
        label={label}
        placeholder={placeholder}
        {...props}
      />
      <FieldHelper error={fieldState.error} helperText={helperText} />
    </>
  );
}

export function Combobox({
  value,
  onChange,
  onBlur,
  options = [],
  label,
  placeholder,
  className,
  inline = false,
  searchable = true,
  disabled = false,
  ...props
}: ComboboxProps) {
  const [open, setOpen] = React.useState(false);
  const selected = options.find((item) => item.id === value);
  const realOnChange = React.useCallback(
    (x: string | null | undefined) => {
      onChange(x);
      onBlur?.();
      setOpen(false);
    },
    [onBlur, onChange],
  );
  const handleOpenChange = React.useCallback(
    (nextOpen: boolean) => {
      setOpen(nextOpen);
      if (!nextOpen) onBlur?.();
    },
    [onBlur],
  );

  if (inline) {
    return (
      <div className={className}>
        <FieldLabel>{label}</FieldLabel>
        <ComboboxSearchArea
          inline
          value={value}
          onChange={onChange}
          options={options}
          searchable={searchable}
          disabled={disabled}
        />
      </div>
    );
  }

  return (
    <Popover.Root open={open} onOpenChange={handleOpenChange}>
      <div className="grow">
        <FieldLabel>{label}</FieldLabel>
        <Popover.Trigger
          type="button"
          disabled={disabled}
          onBlur={() => {
            if (!open) onBlur?.();
          }}
          className={cn(
            'w-full flex bg-accent-2 px-3 py-2 text-sm border rounded-md border-accent-7 justify-between items-center',
            !value && 'text-accent-11',
            'disabled:bg-neutral-2 disabled:border-neutral-7',
          )}
        >
          {value ? selected && (selected.shortLabel ?? itemLabel(selected)) : placeholder}
          <ChevronsDown className="size-4 shrink-0 opacity-50" />
        </Popover.Trigger>
      </div>

      <Popover.Portal>
        <Popover.Content
          className={cn('z-40', className)}
          align="start"
          side="bottom"
          sideOffset={5}
          {...props}
        >
          <ComboboxSearchArea
            value={value}
            onChange={realOnChange}
            options={options}
            searchable={searchable}
            disabled={disabled}
          />
        </Popover.Content>
      </Popover.Portal>
    </Popover.Root>
  );
}

export function ComboboxButton({
  value,
  onChange,
  options = [],
  placeholder,
  className,
  buttonClassName,
  trigger,
  searchable = true,
  disabled,
  ...props
}: Omit<ComboboxProps, 'label' | 'onBlur' | 'value' | 'placeholder' | 'inline'> & {
  value?: string | null;
  placeholder?: string;
  buttonClassName?: string;
  trigger?: React.ReactElement;
}) {
  const [open, setOpen] = React.useState(false);
  const selected = options.find((item) => item.id === value);
  const realOnChange = React.useCallback(
    (x: string | null | undefined) => {
      onChange(x);
      setOpen(false);
    },
    [onChange],
  );

  return (
    <Popover.Root modal open={open} onOpenChange={setOpen}>
      <Popover.Trigger asChild disabled={disabled}>
        {trigger ?? (
          <button
            type="button"
            className={cn(
              buttonCls({ variant: open ? 'primary' : 'outline', size: 'sm' }),
              buttonClassName,
            )}
          >
            {value
              ? selected && (selected.shortLabel ?? itemLabel(selected))
              : placeholder}
            {value && selected?.count != null && (
              <span className="tabular-nums opacity-75">{selected.count}</span>
            )}
            <ChevronDown />
          </button>
        )}
      </Popover.Trigger>

      <Popover.Portal>
        <Popover.Content
          className={cn(
            'z-40 max-h-(--radix-popover-content-available-height)',
            className,
          )}
          align="start"
          side="bottom"
          sideOffset={5}
          {...props}
        >
          <ComboboxSearchArea
            value={value}
            onChange={realOnChange}
            options={options}
            searchable={searchable}
            disabled={disabled}
          />
        </Popover.Content>
      </Popover.Portal>
    </Popover.Root>
  );
}

export const ComboboxSearchArea = React.memo(function ComboboxSearchArea({
  value,
  onChange,
  options,
  inline = false,
  disabled = false,
  searchable = true,
  inputProps,
  inputIcon: InputIcon = Search,
  emptyMessage = 'Nic jsme nenašli.',
}: {
  value?: string | null | undefined;
  onChange: (x: string | null | undefined) => void;
  options: Item[];
  inline?: boolean;
  disabled?: boolean;
  searchable?: boolean;
  inputProps?: React.ComponentProps<typeof Command.Input> & {
    type?: React.HTMLInputTypeAttribute;
  };
  inputIcon?: typeof Search;
  emptyMessage?: React.ReactNode;
}) {
  const hasResults = options.length > 0 || !!emptyMessage;

  return (
    <Command
      tabIndex={searchable ? -1 : 0}
      className={cn(
        'rounded-md border border-accent-7 bg-neutral-1 h-full max-h-full relative',
        !searchable &&
          'focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-accent-9',
      )}
      filter={(_value, search, keywords) =>
        rankItem(keywords?.[0] ?? '', search.trim()).rank /
        (keywords?.[1] === 'disabled' ? 10 : 1)
      }
    >
      {searchable && (
        <div
          className={inputGroupCls({
            className: cn(
              '-m-px w-[calc(100%+2px)]',
              hasResults &&
                'mb-0 [&>*:first-child]:rounded-bl-none [&>*:last-child]:rounded-br-none',
            ),
          })}
          cmdk-input-wrapper=""
        >
          <div className="relative min-w-0 grow">
            <InputIcon
              className="pointer-events-none absolute left-3 top-1/2 size-4 -translate-y-1/2 text-accent-10"
              aria-hidden
            />
            <Command.Input
              autoFocus={!inline}
              placeholder="Vyhledat.."
              disabled={disabled}
              className={inputCls({
                className: cn(
                  'h-10 min-w-0 pl-10 disabled:cursor-not-allowed disabled:opacity-50',
                  hasResults && 'rounded-b-none',
                  value && 'rounded-tr-none',
                ),
              })}
              {...inputProps}
              asChild
            >
              <input type={inputProps?.type ?? 'text'} />
            </Command.Input>
          </div>
          {value && (
            <button
              type="button"
              disabled={disabled}
              className={buttonCls({
                variant: 'outline',
                size: 'none',
                className: 'w-10 shrink-0 [&_svg]:size-4',
              })}
              onClick={() => onChange(null)}
            >
              <XCircle />
            </button>
          )}
        </div>
      )}

      <Command.List
        className={cn(
          'scrollbar overflow-auto overscroll-contain',
          inline
            ? 'max-h-64'
            : 'max-h-[calc(var(--radix-popover-content-available-height)-var(--radix-popover-trigger-height)-15px)]',
          'h-(--cmdk-list-height)',
        )}
      >
        {emptyMessage && (
          <Command.Empty className="flex items-center gap-2 rounded-b-md bg-neutral-2 p-3 text-sm text-neutral-11">
            <Info className="size-4 shrink-0 text-neutral-9" aria-hidden />
            <span>{emptyMessage}</span>
          </Command.Empty>
        )}
        {[false, true].map((itemDisabled) => (
          <Command.Group key={String(itemDisabled)}>
            {options
              .filter((item) => !!item.disabled === itemDisabled)
              .map((item) => (
                <Command.Item
                  value={`${item.id}: ${itemLabel(item)}`}
                  keywords={[itemLabel(item), itemDisabled ? 'disabled' : 'enabled']}
                  key={item.id}
                  disabled={disabled || item.disabled}
                  onSelect={() => onChange(item.id)}
                  className={cn(
                    'relative flex p-2 cursor-default select-none items-center rounded-xs',
                    'text-sm outline-hidden data-[selected=true]:bg-accent-7 data-[selected=true]:text-accent-12 text-accent-11',
                    'data-[disabled=true]:pointer-events-none data-[disabled=true]:opacity-50',
                  )}
                >
                  <Check
                    className={cn(
                      'mr-2 size-4',
                      item.id === value ? 'opacity-100' : 'opacity-0',
                    )}
                  />
                  {itemLabel(item)}
                  {item.count != null && (
                    <span className="ml-auto pl-3 tabular-nums opacity-75">
                      {item.count}
                    </span>
                  )}
                </Command.Item>
              ))}
          </Command.Group>
        ))}
      </Command.List>
    </Command>
  );
});

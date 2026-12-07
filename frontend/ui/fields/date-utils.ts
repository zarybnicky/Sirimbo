const DATE_INPUT_RE = /^(\d{4})-(\d{2})-(\d{2})$/;

export type DatePickerMode = 'date' | 'datetime';

function parseDateInputValue(value: string) {
  const match = DATE_INPUT_RE.exec(value);
  if (!match) return null;

  const [, yearText, monthText, dayText] = match;
  if (!yearText || !monthText || !dayText) return null;

  const year = Number.parseInt(yearText, 10);
  const month = Number.parseInt(monthText, 10);
  const day = Number.parseInt(dayText, 10);
  const date = new Date(Date.UTC(year, month - 1, day));

  if (
    date.getUTCFullYear() !== year ||
    date.getUTCMonth() !== month - 1 ||
    date.getUTCDate() !== day
  ) {
    return null;
  }

  return date;
}

export function formatDatePickerValue(
  value: string | null | undefined,
  valueMode: DatePickerMode,
) {
  if (!value) return '';

  if (valueMode === 'date') {
    return parseDateInputValue(value) ? value : '';
  }

  const date = new Date(value);
  if (Number.isNaN(date.valueOf())) return '';

  return [
    date.getUTCFullYear(),
    (date.getUTCMonth() + 1).toString().padStart(2, '0'),
    date.getUTCDate().toString().padStart(2, '0'),
  ].join('-');
}

export function parseDatePickerValue(value: string, valueMode: DatePickerMode) {
  const parsed = parseDateInputValue(value);
  if (!parsed) return null;

  return valueMode === 'date' ? value : parsed.toISOString();
}

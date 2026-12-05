'use client';

import * as React from 'react';
import { fullDateFormatter } from '@/ui/format';
import { FormResponsesDocument } from '@/graphql/Crm';
import { parseAsString, useQueryState } from 'nuqs';
import { useQuery } from 'urql';
import { PageHeader } from '@/ui/PageHeader';
import { buttonCls } from '@/ui/style';
import { Table } from '@/ui/Table';
import { RadioGroup } from '@/ui/fields/RadioGroupField.tsx';

export function Crm() {
  const [{ data, fetching, error }] = useQuery({ query: FormResponsesDocument });

  const dataset = data?.formResponses?.nodes;

  const types = React.useMemo(() => {
    const types = new Set<string>();
    for (const entry of dataset ?? []) {
      if (entry.type !== 'Zpětná vazba, web 05/2023') types.add(entry.type);
    }
    return [...types].toSorted();
  }, [dataset]);

  const [type, setType] = useQueryState(
    'type',
    parseAsString.withOptions({ history: 'push' }),
  );
  const selectedType = types.find((available) => available === type) ?? types[0];
  const currentData = React.useMemo(() => {
    return dataset?.filter((x) => x.type === selectedType) ?? [];
  }, [dataset, selectedType]);

  const columns = React.useMemo(
    () =>
      [...new Set(currentData.flatMap(({ data }) => Object.keys(data ?? {})))].toSorted(),
    [currentData],
  );

  return (
    <div className="container col-feature">
      <PageHeader title="Odeslané formuláře">
        <a
          href="/crm/export"
          download
          className={buttonCls({ variant: 'outline', size: 'sm' })}
        >
          Export všech
        </a>
      </PageHeader>

      <RadioGroup
        className="grow"
        value={selectedType ?? ''}
        options={types.map((type) => ({ id: type, label: type }))}
        onValueChange={setType}
      />

      <Table
        className="mt-3 text-neutral-12"
        busy={fetching}
        error={error}
        columns={[
          ...columns,
          <span key="createdAt" className="block text-right">
            Vytvořeno
          </span>,
        ]}
      >
        {currentData.map((row) => (
          <tr key={row.id} className="even:bg-neutral-2 odd:bg-neutral-1">
            {columns.map((x) => (
              <td key={x}>
                {x === 'date' ? (
                  fullDateFormatter.format(new Date(row.data[x] as string))
                ) : x === 'email' && row.data[x] ? (
                  <a className="underline" href={`mailto:${row.data[x]}`}>
                    {row.data[x]}
                  </a>
                ) : x === 'phone' && row.data[x] ? (
                  <a
                    className="underline"
                    href={`tel:${String(row.data[x]).replaceAll(' ', '')}`}
                  >
                    {row.data[x]}
                  </a>
                ) : (
                  row.data[x]
                )}
              </td>
            ))}
            <td className="text-right">
              {row.createdAt ? fullDateFormatter.format(new Date(row.createdAt)) : ''}
            </td>
          </tr>
        ))}
      </Table>
    </div>
  );
}

import React from 'react';
import { parseAsBoolean, parseAsString, useQueryStates } from 'nuqs';
import { useQuery } from 'urql';
import { PersonAccountsDocument } from '@/graphql/Person';
import { moneyFormatter } from '@/ui/format';
import { buttonCls } from '@/ui/style';
import { Table } from '@/ui/Table';
import { SortButton } from '@/ui/SortButton';
import { compareText } from '@/lib/compare';
import { Download } from 'lucide-react';
import { EntityLink } from '@/ui/EntityLink';

export const AccountList = React.memo(function AccountList() {
  const [{ data, fetching, error }] = useQuery({ query: PersonAccountsDocument });
  const [sortFilter, setSort] = useQueryStates(
    {
      column: parseAsString.withDefault('name'),
      descending: parseAsBoolean.withDefault(false),
    },
    { history: 'push', urlKeys: { column: 'sort' } },
  );
  const people = data?.people?.nodes ?? [];
  const currencies = [
    ...new Set(people.flatMap((p) => p.accountsList.map((x) => x.currency))),
  ].toSorted(compareText);
  const columns = [
    { id: 'name', label: 'Osoba' },
    ...currencies.map((currency) => ({
      id: currency,
      label: currencies.length === 1 ? 'Zůstatek' : `Zůstatek (${currency})`,
    })),
  ];
  const sort = columns.some(({ id }) => id === sortFilter.column)
    ? sortFilter
    : { column: 'name', descending: false };
  const rows = people.toSorted((a, b) => {
    const nameOrder =
      compareText(a.lastName, b.lastName) || compareText(a.firstName, b.firstName);
    if (sort.column === 'name') return sort.descending ? -nameOrder : nameOrder;

    const left = a.accountsList.find((x) => x.currency === sort.column);
    const right = b.accountsList.find((x) => x.currency === sort.column);
    if (!left || !right) return left ? -1 : right ? 1 : nameOrder;
    const balanceOrder = Number(left.balance ?? '0') - Number(right.balance ?? '0');
    return (sort.descending ? -balanceOrder : balanceOrder) || nameOrder;
  });

  return (
    <Table
      actions={
        <a
          href="/platby/export-credit"
          download
          className={buttonCls({ display: 'compact', variant: 'outline', size: 'sm' })}
        >
          <Download />
          Export
        </a>
      }
      columns={columns.map(({ id, label }) => (
        <div key={id} className={id === 'name' ? undefined : 'text-right'}>
          <SortButton column={id} value={sort} onChange={setSort}>
            {label}
          </SortButton>
        </div>
      ))}
      busy={fetching}
      error={error}
      empty="Žádné kreditové účty"
    >
      {rows
        .filter((x) => x.accountsList.length > 0)
        .map((p) => (
          <tr key={p.id}>
            <th scope="row">
              <EntityLink type="person" entity={p} />
            </th>
            {currencies.map((c) => (
              <td key={c} className="whitespace-nowrap text-right">
                {moneyFormatter.format(p.accountsList.find((x) => x.currency === c))}
              </td>
            ))}
          </tr>
        ))}
    </Table>
  );
});

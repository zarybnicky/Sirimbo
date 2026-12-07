import { Table } from '@/ui/Table';
import Link from 'next/link';
import { Layout } from '@/ui/Layout';
import { PageHeader } from '@/ui/PageHeader';
import { buttonCls } from '@/ui/style';
import { getRequestContext } from '@/lib/server/tenant';
import { FederationListDocument } from '@/graphql/Federation';
import { Metadata } from 'next';
import { FederationTenantMembers } from './FederationTenantMembers';
import {
  compareAgeRanges,
  formatAgeGroup,
  formatAgeRange,
  formatAgeRangeForYear,
} from '@/ui/csts';
import { AgeGroupRulesDocument } from '@/graphql/AgeGroups';
import { executeGraphql } from '@/lib/server/graphql';
import * as Collapsible from '@radix-ui/react-collapsible';
import { ChevronDown } from 'lucide-react';

export const metadata: Metadata = {
  title: 'Soutěžní data',
  robots: { index: false, follow: false },
};

export default async function FederationsPage() {
  const { auth } = await getRequestContext();
  if (!auth.isMember) return <Layout requireMember />;
  const { federationsList: federations } = await executeGraphql(FederationListDocument);
  return (
    <Layout requireMember>
      <PageHeader
        title="Soutěžní data"
        primary="results"
        actions={[
          {
            id: 'results',
            key: 'results',
            label: 'Výsledky klubu',
            href: '/federated/results',
          },
        ]}
      />
      <Table columns={['Organizace', 'Soutěže', 'Osoby', 'Soutěžící']} className="mb-4">
        {federations?.map((federation) => (
          <tr key={federation.code}>
            <th scope="row">
              <Link
                className="text-accent-11 underline"
                href={`/federated/${federation.code}`}
              >
                {federation.name}
              </Link>
            </th>
            <td>{federation.events?.totalCount}</td>
            <td>{federation.people?.totalCount}</td>
            <td>{federation.competitors?.totalCount}</td>
          </tr>
        ))}
      </Table>

      <div className="mb-2 space-y-2">
        {[
          { title: 'Tempo tanců', table: <DanceTempoTable /> },
          { title: 'Tance v třídách', table: <DanceCategoryTable /> },
          { title: 'Věkové kategorie', table: <AgeCategoryTable /> },
        ].map(({ title, table }) => (
          <Collapsible.Root key={title}>
            <Collapsible.Trigger
              className={buttonCls({
                variant: 'outline',
                display: 'compact',
                className: 'group w-full justify-between',
              })}
            >
              {title}
              <ChevronDown
                aria-hidden
                className="transition-transform group-data-[state=open]:rotate-180"
              />
            </Collapsible.Trigger>
            <Collapsible.Content className="mt-2">{table}</Collapsible.Content>
          </Collapsible.Root>
        ))}
      </div>
      <FederationTenantMembers />
    </Layout>
  );
}

function DanceTempoTable() {
  const standardTempo = [
    ['Waltz', '28–30'],
    ['Tango', '31–33'],
    ['Valčík', '58–60'],
    ['Slowfoxtrot', '28–30'],
    ['Quickstep', '50–52'],
  ] as const;
  const latinTempo = [
    ['Samba', '50–52'],
    ['Chacha', '30–32'],
    ['Rumba', '25–27'],
    ['Paso doble', '60–62'],
    ['Jive', '42–44'],
    ['Polka', '58–60'],
  ] as const;

  const tables = [
    { name: 'STT', tempos: standardTempo },
    { name: 'LAT', tempos: latinTempo },
  ];

  return (
    <div className="flex w-full flex-wrap justify-stretch gap-2">
      {tables.map(({ name, tempos }) => (
        <Table key={name} columns={[name, 'Taktů/min']} className="flex-1">
          {tempos.map(([dance, tempo]) => (
            <tr key={dance}>
              <td>{dance}</td>
              <td>{tempo}</td>
            </tr>
          ))}
        </Table>
      ))}
    </div>
  );
}

function DanceCategoryTable() {
  const classDances = [
    ['Do 8 let', 'E', '-', '-', '3T: Wa, Ch, Po'],
    ['Děti I, II', 'E', '-', '-', '5T: Wa, Qs, Ch, Ji, Po'],
    ['', 'D', 'Wa, Tg, Qs', 'Sa, Ch, Ji, Po', '7T'],
    ['', 'C', 'Wa, Tg, Va, Qs', 'Sa, Ch, Ru, Ji', '8T'],
    ['Junioři I a výše', 'E', 'Wa, Tg, Qs', 'Sa, Ch, Ji', '6T'],
    ['', 'D', 'Wa, Tg, Va, Qs', 'Sa, Ch, Ru, Ji', '8T'],
    ['', 'C, B, A, M, P', 'Wa, Tg, Va, Qs, Sf, Qs', 'Sa, Ch, Ru, Pd, Ji', '10T'],
  ] as const;

  return (
    <Table columns={['Kategorie', 'Třída', 'STT', 'LAT', 'Kombi']}>
      {classDances.map(([category, danceClass, standard, latin, combined], i) => (
        <tr key={`${category || 'same'}-${danceClass}-${i}`}>
          <td>{category}</td>
          <td>{danceClass}</td>
          <td>{standard}</td>
          <td>{latin}</td>
          <td>{combined}</td>
        </tr>
      ))}
    </Table>
  );
}

async function AgeCategoryTable() {
  const year = new Date().getFullYear();
  const { ageGroupsList } = await executeGraphql(AgeGroupRulesDocument);
  const categories = (ageGroupsList ?? [])
    .flatMap(({ coupleRules, code, name }) =>
      coupleRules.map((rule) => ({ code, name, ...rule })),
    )
    .toSorted((a, b) => compareAgeRanges(a.olderAge, b.olderAge));

  return (
    <Table
      columns={[
        'Kategorie',
        { label: 'Starší partner', colSpan: 2 },
        { label: 'Mladší partner', colSpan: 2 },
      ]}
    >
      {categories.map((c) => (
        <tr key={c.code}>
          <td>{formatAgeGroup(c)}</td>
          <td>
            <span className="inline-block bg-accent-3 m-1 py-1 px-2 rounded-md whitespace-nowrap">
              {formatAgeRange(c.olderAge)}
            </span>
          </td>
          <td>{formatAgeRangeForYear(year, c.olderAge)}</td>
          <td>
            <span className="inline-block bg-accent-3 m-1 py-1 px-2 rounded-md whitespace-nowrap">
              {formatAgeRange(c.youngerAge)}
            </span>
          </td>
          <td>{formatAgeRangeForYear(year, c.youngerAge)}</td>
        </tr>
      ))}
    </Table>
  );
}

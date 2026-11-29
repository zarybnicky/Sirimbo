import { Table } from '@/ui/Table';
import Link from 'next/link';
import { Layout } from '@/ui/Layout';
import { PageHeader } from '@/ui/PageHeader';
import { getRequestContext } from '@/lib/server/tenant';
import { executeGraphql } from '@/lib/server/graphql';
import { FederationListDocument } from '@/graphql/Federation';
import { Metadata } from 'next';
import { FederationTenantMembers } from './FederationTenantMembers';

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
      <FederationTenantMembers />
    </Layout>
  );
}

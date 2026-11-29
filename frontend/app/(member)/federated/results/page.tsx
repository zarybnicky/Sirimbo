import type { Metadata } from 'next';
import { Layout } from '@/ui/Layout';
import { PageHeader } from '@/ui/PageHeader';
import { getRequestContext } from '@/lib/server/tenant';
import { TenantResults } from './TenantResults';

export const metadata: Metadata = {
  title: 'Výsledky klubu',
  robots: { index: false, follow: false },
};

export default async function Page() {
  const { auth } = await getRequestContext();
  if (!auth.isMember) return <Layout requireMember />;
  return (
    <Layout requireMember>
      <PageHeader
        title="Výsledky klubu"
        breadcrumbs={[{ title: 'Soutěžní data', href: '/federated' }]}
      />
      <TenantResults />
    </Layout>
  );
}

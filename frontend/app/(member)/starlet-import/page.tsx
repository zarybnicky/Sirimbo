import { getRequestContext } from '@/lib/server/tenant';
import { Layout } from '@/ui/Layout';
import { PageHeader } from '@/ui/PageHeader';
import type { Metadata } from 'next';
import { notFound } from 'next/navigation';
import { StarletImport } from './StarletImport';

export const metadata: Metadata = {
  title: 'Nastavení importu',
  robots: { index: false, follow: false },
};

export default async function StarletImportPage() {
  const { tenant } = await getRequestContext();
  if (!tenant.features.includes('STARLET_IMPORT')) notFound();

  return (
    <Layout requireAdmin requireStarletImport>
      <PageHeader title="Nastavení importu" />
      <StarletImport />
    </Layout>
  );
}

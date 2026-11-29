import { Layout } from '@/ui/Layout';
import type { Metadata } from 'next';
import { Tenant } from './Tenant';

export const metadata: Metadata = {
  title: 'Klub',
  robots: { index: false, follow: false },
};

export default function TenantPage() {
  return (
    <Layout requireMember>
      <Tenant />
    </Layout>
  );
}

import { getRequestContext } from '@/lib/server/tenant';
import type { TenantPublicSiteConfig } from '@/tenant/types';
import { Layout } from '@/ui/Layout';
import { redirect } from 'next/navigation';
import type { ReactNode } from 'react';

export default async function PublicLayout({ children }: { children: ReactNode }) {
  const { tenant } = await getRequestContext();
  if (!tenant.features.includes('PUBLIC_SITE')) redirect('/dashboard');

  const structuredData = getTenantStructuredData(tenant.name, tenant.origin, tenant.config?.publicSite);

  return (
    <>
      {structuredData.length > 0 && <JsonLd data={structuredData} />}
      <Layout showTopMenu>{children}</Layout>
    </>
  );
}

function getTenantStructuredData(name: string, origin: string | undefined, site?: TenantPublicSiteConfig) {
  if (!site || !origin) return [];

  const organization = site.organization;

  return [
    {
      '@context': 'https://schema.org',
      '@type': 'SportsOrganization',
      '@id': `${origin}/#organization`,
      name,
      legalName: organization.legalName,
      url: origin,
      logo: new URL(organization.logo, origin).toString(),
      email: organization.email,
      telephone: organization.telephone,
      sameAs: organization.sameAs,
      address: organization.address
        ? {
            '@type': 'PostalAddress',
            ...organization.address,
          }
        : undefined,
    },
    {
      '@context': 'https://schema.org',
      '@type': 'WebSite',
      '@id': `${origin}/#website`,
      name,
      url: origin,
      inLanguage: 'cs-CZ',
      publisher: {
        '@id': `${origin}/#organization`,
      },
    },
  ];
}

type JsonLdValue =
  | string
  | number
  | boolean
  | null
  | undefined
  | JsonLdValue[]
  | { [key: string]: JsonLdValue };

function JsonLd({ data }: { data: JsonLdValue | JsonLdValue[] }) {
  return (
    <script
      type="application/ld+json"
      dangerouslySetInnerHTML={{
        __html: JSON.stringify(data).replaceAll('<', String.raw`\u003c`),
      }}
    />
  );
}

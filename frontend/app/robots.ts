import { getRequestContext } from '@/lib/server/tenant';
import type { MetadataRoute } from 'next';

export const dynamic = 'force-dynamic';

export default async function robots(): Promise<MetadataRoute.Robots> {
  const { tenant } = await getRequestContext();

  return {
    rules: {
      crawlDelay: 1,
    },
    sitemap: tenant.origin ? new URL('/sitemap.xml', tenant.origin).toString() : undefined,
  };
}

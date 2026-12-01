import { LocationDocument } from '@/graphql/Location';
import { executeGraphql } from '@/lib/server/graphql';
import { Layout } from '@/ui/Layout';
import { stripHtml } from '@/lib/stripHtml';
import type { Metadata } from 'next';
import { notFound } from 'next/navigation';
import { cache } from 'react';
import { Location } from './Location';

type Props = {
  params: Promise<{ id: string }>;
};

const getLocation = cache(async (id: string) => {
  if (!/^\d{1,18}$/.test(id)) return null;
  const start = new Date().toISOString();
  const result = await executeGraphql(LocationDocument, {
    id,
    eventsCondition: { overlaps: { start }, locationId: { eq: id } },
    withEvents: true,
  });
  return result.location && { data: result, start };
});

export async function generateMetadata({ params }: Props): Promise<Metadata> {
  const { id } = await params;
  const result = await getLocation(id);
  if (!result?.data?.location) notFound();

  const location = result.data.location;
  const title = location.longName || location.name;
  const description = stripHtml(location.description) || undefined;
  const canonicalPath = `/lokality/${location.id}`;

  return {
    title,
    description,
    alternates: { canonical: canonicalPath },
    openGraph: {
      title,
      description,
      url: canonicalPath,
      ...(location.coverImage ? { images: [{ url: location.coverImage.url, alt: title }] } : {}),
    },
    twitter: {
      title,
      description,
      ...(location.coverImage ? { card: 'summary_large_image', images: [{ url: location.coverImage.url, alt: title }] }
        : {}),
    },
    robots: { index: false, follow: false },
  };
}

export default async function LocationPage({ params }: Props) {
  const { id } = await params;
  const result = await getLocation(id);
  if (!result?.data?.location) notFound();

  return (
    <Layout>
      <Location
        initialLocation={result.data.location}
        initialEvents={result.data.eventsList ?? []}
        start={result.start}
      />
    </Layout>
  );
}

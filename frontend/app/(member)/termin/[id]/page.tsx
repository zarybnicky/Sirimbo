import { EventWithAttendanceDocument } from '@/graphql/Event';
import { executeGraphql } from '@/lib/server/graphql';
import { stripHtml } from '@/lib/stripHtml';
import { getRequestContext } from '@/lib/server/tenant';
import type { Metadata } from 'next';
import { notFound } from 'next/navigation';
import { cache } from 'react';
import { EventView } from './EventView.tsx';

type PageProps = {
  params: Promise<{ id: string }>;
  searchParams: Promise<{ share?: string | string[] }>;
};

const loadEvent = cache(async (id: string, share: string) => {
  if (!/^\d{1,18}$/.test(id)) return null;
  const { pgSettings } = await getRequestContext(share);
  const data = await executeGraphql(EventWithAttendanceDocument, { id }, { pgSettings });
  return data.event;
});

async function resolvePage(props: PageProps) {
  const [{ id }, search] = await Promise.all([props.params, props.searchParams]);
  const token = Array.isArray(search.share) ? search.share[0] : search.share;
  const shareToken = /^[A-Za-z0-9_-]{32}$/.test(token ?? '') ? token : undefined;
  return {
    id,
    hasShareToken: !!shareToken,
    event: await loadEvent(id, shareToken ?? id),
  };
}

export async function generateMetadata(props: PageProps): Promise<Metadata> {
  const { id, hasShareToken, event } = await resolvePage(props);
  const title = event?.name?.trim() || `Termín ${id}`;
  const description = stripHtml(event?.description) || undefined;
  const canonicalPath = `/termin/${id}`;

  return {
    title,
    description,
    alternates: { canonical: canonicalPath },
    openGraph: {
      title,
      description,
      url: canonicalPath,
      ...(event?.coverImage
        ? { images: [{ url: event.coverImage.url, alt: title }] }
        : {}),
    },
    twitter: {
      title,
      description,
      ...(event?.coverImage
        ? {
            card: 'summary_large_image',
            images: [{ url: event.coverImage.url, alt: title }],
          }
        : {}),
    },
    robots: hasShareToken || !event ? { index: false, follow: false } : undefined,
  };
}

export default async function EventPage(props: PageProps) {
  const { hasShareToken, event } = await resolvePage(props);
  if (!event) notFound();
  return <EventView initialEvent={event} hasShareToken={hasShareToken} />;
}

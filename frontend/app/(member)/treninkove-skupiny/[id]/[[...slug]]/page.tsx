import { CohortDocument } from '@/graphql/Cohorts';
import { executeGraphql } from '@/lib/server/graphql';
import { slugify } from '@/lib/slugify';
import { stripHtml } from '@/lib/stripHtml';
import type { Metadata } from 'next';
import { notFound, redirect } from 'next/navigation';
import { cache } from 'react';
import { Cohort } from './Cohort';

type Props = {
  params: Promise<{ id: string; slug?: string[] }>;
};

const getCohort = cache(async (id: string) => {
  if (!/^\d{1,18}$/.test(id)) return null;
  return executeGraphql(CohortDocument, {
    id,
    withMembers: true,
  }).then((x) => x.cohort);
});

export async function generateMetadata({ params }: Props): Promise<Metadata> {
  const { id } = await params;
  const cohort = await getCohort(id);
  if (!cohort) notFound();

  const description = stripHtml(cohort.description) || cohort.name;
  const canonicalPath = `/treninkove-skupiny/${cohort.id}/${slugify(cohort.name)}`;

  return {
    title: cohort.name,
    description,
    alternates: {
      canonical: canonicalPath,
    },
    openGraph: {
      ...inherited.openGraph,
      title: cohort.name,
      description,
      url: canonicalPath,
      ...(cohort.image ? { images: [{ url: cohort.image.url, alt: cohort.name }] } : {}),
    },
    twitter: {
      ...inherited.twitter,
      title: cohort.name,
      description,
      ...(cohort.image
        ? {
            card: 'summary_large_image',
            images: [{ url: cohort.image.url, alt: cohort.name }],
          }
        : {}),
    },
    robots:
      cohort.isVisible && !cohort.isArchived
        ? undefined
        : { index: false, follow: false },
  };
}

export default async function CohortPage({ params }: Props) {
  const { id, slug } = await params;
  const cohort = await getCohort(id);
  if (!cohort) notFound();

  const expectedSlug = slugify(cohort.name);
  if (slug?.join('/') !== expectedSlug) {
    redirect(`/treninkove-skupiny/${cohort.id}/${expectedSlug}`);
  }

  return (
    <Cohort
      initialCohort={cohort}
      initialMemberCount={cohort.cohortMembershipsList?.length ?? 0}
    />
  );
}

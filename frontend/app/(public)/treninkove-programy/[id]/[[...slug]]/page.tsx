import { CohortGroupDocument } from '@/graphql/CohortGroup';
import { executeGraphql } from '@/lib/server/graphql';
import { slugify } from '@/lib/slugify';
import { stripHtml } from '@/lib/stripHtml';
import type { Metadata } from 'next';
import { notFound, redirect } from 'next/navigation';
import { cache } from 'react';
import { PageHeader } from '@/ui/PageHeader';
import { RichTextView } from '@/ui/RichTextView';
import { cardCls } from '@/ui/style';
import { EntityLink } from '@/ui/EntityLink';

type Props = {
  params: Promise<{
    id: string;
    slug?: string[];
  }>;
};

const getTrainingProgram = cache(async (id: string) => {
  if (!/^\d{1,18}$/.test(id)) return null;
  return executeGraphql(CohortGroupDocument, { id }).then((x) => x.cohortGroup);
});

export async function generateMetadata({ params }: Props): Promise<Metadata> {
  const { id } = await params;
  const item = await getTrainingProgram(id);
  if (!item) notFound();

  return {
    title: item.name,
    description: stripHtml(item.description) || item.name,
    alternates: {
      canonical: `/treninkove-programy/${item.id}/${slugify(item.name)}`,
    },
    robots: item.isPublic ? undefined : { index: false, follow: false },
  };
}

export default async function TrainingProgramPage({ params }: Props) {
  const { id, slug } = await params;
  const item = await getTrainingProgram(id);
  if (!item) notFound();

  const expectedSlug = slugify(item.name);
  if (slug?.join('/') !== expectedSlug) {
    redirect(`/treninkove-programy/${item.id}/${expectedSlug}`);
  }

  return (
    <>
      <PageHeader
        title={item.name}
        breadcrumbs={[{ title: 'Tréninkové programy', href: '/treninkove-programy' }]}
      />
      <RichTextView value={item.description} />
      {item.cohortsList.map((cohort) => (
        <div
          key={cohort.id}
          className={cardCls({ className: 'group break-inside-avoid pl-8' })}
        >
          <h5 className="text-xl underline">
            <EntityLink type="cohort" entity={cohort} />
          </h5>
          <div className="font-bold mb-2">{cohort.location}</div>
          <RichTextView
            value={cohort.description.replaceAll('&nbsp;', ' ').replaceAll('<br /> ', '')}
          />
          <div
            className="absolute rounded-l-lg w-4 border-r border-neutral-6 shadow-xs inset-y-0 left-0"
            style={{ backgroundColor: cohort.colorRgb }}
          />
        </div>
      ))}
    </>
  );
}

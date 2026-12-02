import type { Metadata } from 'next';
import { AnnouncementForm } from '@/ui/forms/AnnouncementForm';
import { PageHeader } from '@/ui/PageHeader';

export const metadata: Metadata = {
  title: 'Nový příspěvek',
  robots: { index: false, follow: false },
};

export default function CreateAnnouncementPage() {
  return (
    <>
      <PageHeader
        title="Nový příspěvek"
        breadcrumbs={[{ title: 'Nástěnka', href: '/nastenka' }]}
      />
      <AnnouncementForm />
    </>
  );
}

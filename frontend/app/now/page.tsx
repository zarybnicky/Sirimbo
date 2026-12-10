import type { Metadata } from 'next';

import NowPage from './NowPageClient';

export const metadata: Metadata = {
  title: 'Právě probíhá',
  robots: { index: false, follow: false },
};

export default function Page() {
  return (
    <div className="min-h-screen bg-neutral-1 text-accent-12">
      <div className="mx-auto w-full max-w-7xl px-2 py-4">
        <NowPage />
      </div>
    </div>
  );
}

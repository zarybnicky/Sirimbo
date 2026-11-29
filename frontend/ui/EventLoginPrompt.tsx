'use client';

import { useAuth } from '@/lib/auth';
import { TenantsDocument } from '@/graphql/Tenant';
import OlympLogo from '@/tenant/olymp/logo.webp';
import KometaLogo from '@/tenant/kometa/logo-white.webp';
import StarletLogo from '@/tenant/starlet/starlet-logo-mobile.png';
import Image from '@/ui/Image';
import { FormError } from '@/ui/form';
import { useSearchParams } from 'next/navigation';
import { useState } from 'react';
import { useQuery } from 'urql';

const logos: Record<string, typeof OlympLogo> = {
  1: OlympLogo,
  2: KometaLogo,
  3: StarletLogo,
};

export function EventLoginPrompt({ eventId }: { eventId: string }) {
  const auth = useAuth();
  const search = useSearchParams();
  const [dismissed, setDismissed] = useState(false);
  const [tenants] = useQuery({
    query: TenantsDocument,
    pause: auth.isLoggedIn || dismissed,
  });
  if (auth.isLoggedIn || dismissed) return null;

  return (
    <div className="grid gap-3">
      <div className="font-medium">Máte už účet? Přihlaste se přes svůj klub.</div>
      {search?.get('login') === 'failed' && (
        <FormError error="Přihlášení vypršelo nebo se nezdařilo. Vyberte klub a zkuste to znovu." />
      )}
      <FormError error={tenants.error} />
      <form method="get" className="grid grid-cols-3 gap-2">
        <input type="hidden" name="event" value={eventId} />
        {tenants.data?.tenantsList?.map(({ id, name, origins }) => {
          const logo = logos[id];
          if (!origins[0] || !logo) return null;

          return (
            <button
              key={id}
              type="submit"
              data-tenant={id}
              formAction={`https://${origins[0]}/api/auth/handoff`}
              className={`min-w-0 cursor-pointer rounded-md hover:opacity-80 focus-visible:outline-2 focus-visible:outline-offset-4 focus-visible:outline-accent-9 ${id === '2' ? 'bg-[#BE9F69]' : 'bg-accent-9'}`}
            >
              <Image
                src={logo}
                alt={name}
                sizes="160px"
                className="h-16 w-full object-contain"
              />
            </button>
          );
        })}
      </form>
      <button
        type="button"
        className="justify-self-start text-sm text-neutral-11 underline hover:text-neutral-12"
        onClick={() => setDismissed(true)}
      >
        Nemám účet
      </button>
    </div>
  );
}

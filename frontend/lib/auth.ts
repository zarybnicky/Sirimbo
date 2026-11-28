import { atom, createStore, useAtomValue } from 'jotai';
import { type AccessRequirements, type JwtClaims, resolveAuth, type ResolvedAuth } from '@/lib/auth-claims';
import { logoutAction } from '@/lib/server/auth-actions.ts';
import type { CoupleFragment } from '@/graphql/Memberships';
import type { UserAuthFragment } from '@/graphql/CurrentUser';
import type { TenantConfigFragment } from '@/graphql/Tenant';
import { getCookie, setCookie } from 'cookies-next/client';

export type RequestAuthState = {
  claims: JwtClaims | null;
  user: UserAuthFragment | null;
};

export const authAtom = atom<RequestAuthState>({ claims: null, user: null });
export const tenantAtom = atom(null! as TenantConfigFragment);

export interface AuthState extends ResolvedAuth {
  canAccess: (requirements: AccessRequirements) => boolean;
  user: Pick<UserAuthFragment, 'id' | 'uLogin' | 'uEmail' | 'pendingApplications'> | null;
  persons: NonNullable<UserAuthFragment['userProxiesList'][number]['person']>[];
  couples: CoupleFragment[];
}

export const storeRef = {
  current: createStore(),
  resetUrqlClient() {},
};

export const tenantIdAtom = atom<string, [TenantConfigFragment], void>(
  (get) => get(tenantAtom).id,
  (_get, set, tenant) => {
    set(tenantAtom, tenant);

    if (typeof window === 'undefined') return;

    if (getCookie('tenant_id') !== tenant.id) {
      const { hostname, protocol } = window.location;
      setCookie('tenant_id', tenant.id, {
        path: '/',
        domain:
          hostname === 'localhost' || hostname === '127.0.0.1'
            ? undefined
            : hostname.replace(/^www\./, ''),
        sameSite: 'lax',
        secure: protocol === 'https:',
        expires: new Date(Date.now() + 1000 * 60 * 60 * 24 * 365 * 10),
      });
    }

    document.documentElement.dataset.tenant = tenant.id;
  },
);

const signedInAuthAtom = atom((get) => {
  const session = get(authAtom);
  return session.claims && session.user ? session : null;
});

const authHelpersAtom = atom<AuthState>((get) => {
  const session = get(signedInAuthAtom);
  const tenant = get(tenantAtom);
  const user = session?.user ?? null;
  const auth = resolveAuth(session?.claims, tenant.id);
  const persons = user?.userProxiesList.flatMap((x) => x.person || []) ?? [];
  return {
    ...auth,
    user,
    persons,
    couples: persons.flatMap((x) => x.couplesList || []),
    canAccess: (reqs: AccessRequirements) =>
      (!reqs.requireLoggedIn || auth.isLoggedIn) &&
      (!reqs.requireMember || auth.isMember) &&
      (!reqs.requireTrainer || auth.isTrainer) &&
      (!reqs.requireAdmin || auth.isAdmin) &&
      (!reqs.requireSystemAdmin || auth.isSystemAdmin) &&
      (!reqs.requirePublicSite || tenant.features.includes('PUBLIC_SITE')) &&
      (!reqs.requireStarletImport || tenant.features.includes('STARLET_IMPORT')),
  };
});

const copyright: Record<string, string> = {
  1: '© 2026 TK Olymp Olomouc, z. s.',
  2: '© 2026 DSP Kometa Brno, z. s.',
  3: '© 2026 TK Starlet Brno, z. s.',
  4: '© 2026 DSP Kometa Brno, z. s.',
};

export function useTenantConfig() {
  const tenant = useAtomValue(tenantAtom);
  return {
    ...tenant,
    publicSite: tenant.features.includes('PUBLIC_SITE'),
    enableStarletImport: tenant.features.includes('STARLET_IMPORT'),
    copyrightLine: copyright[tenant.id] ?? tenant.name,
    facebookPixelId: tenant.id === '1' ? '704526480597551' : undefined,
  };
}
export const useAuth = () => useAtomValue(authHelpersAtom);

export async function signOut() {
  await logoutAction();
  storeRef.current.set(authAtom, { claims: null, user: null });
  storeRef.resetUrqlClient();
}

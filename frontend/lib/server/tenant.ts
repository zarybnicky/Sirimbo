import 'server-only';

import type { TenantFeature } from '@/graphql/Tenant';
import {
  normalizeClaims,
  resolveAuth,
  roleInTenant,
  type JwtClaims,
} from '@/lib/auth-claims';
import { tenants, type ITenantsResult } from '@/lib/auth.queries';
import type { TenantConfig } from '@/tenant/types';

import { config as kometaConfig } from '@/tenant/kometa/config';
import { config as olympConfig } from '@/tenant/olymp/config';
import { config as starletConfig } from '@/tenant/starlet/config';
import jwt from 'jsonwebtoken';
import { cookies, headers } from 'next/headers';
import { cache } from 'react';
import { runQuery } from './postgresql';

const defaultTenantId = '1';

export const SESSION_COOKIE = 'rozpisovnik';

export const getRequestContext = cache(
  async (eventShare?: string, apiRequest?: Request) => {
    const cookieStore = await cookies();
    const authorization = apiRequest?.headers.get('authorization');
    const token = authorization?.toLowerCase().startsWith('bearer ')
      ? authorization.slice(7)
      : cookieStore.get(SESSION_COOKIE)?.value;
    let claims: JwtClaims | null = null;

    if (token) {
      try {
        const payload = jwt.verify(token, process.env.JWT_SECRET!, {
          algorithms: ['HS256'],
          ignoreExpiration: true,
        }) as JwtClaims;
        claims = normalizeClaims(payload);
      } catch (error) {
        if (!(error instanceof jwt.JsonWebTokenError)) throw error;
      }
    }

    const tenant = await getRequestTenant(
      await headers(),
      cookieStore.get('tenant_id')?.value,
      apiRequest?.headers.get('x-tenant-id'),
    );
    eventShare ??= apiRequest?.headers.get('x-event-share') ?? undefined;
    return {
      claims,
      tenant,
      auth: resolveAuth(claims, tenant.id),
      pgSettings: buildPgSettings(claims, tenant.id, eventShare),
    };
  },
);

export async function getRequestTenant(
  headers: Headers,
  preferredId?: string,
  apiTenantId?: string | null,
) {
  const tenants = await getTenants();
  const apiTenant = apiTenantId && tenants.find((x) => x.id === apiTenantId);
  if (apiTenant) return apiTenant;

  const host = headers.get('x-forwarded-host') ?? headers.get('host');
  const hostname = host?.split(',', 1)[0]?.trim().split(':', 1)[0]?.toLowerCase();
  const matches = hostname ? tenants.filter((x) => x.origins.includes(hostname)) : [];
  if (process.env.NODE_ENV === 'production' && matches.length === 1) {
    return matches[0]!;
  }
  const tenant = tenants.find((x) => x.id === preferredId) ?? matches.at(-1) ??
    tenants.find((x) => x.id === defaultTenantId);
  if (!tenant) throw new Error('Missing default tenant');
  return tenant;
}

export function buildPgSettings(
  claims: JwtClaims | null,
  tenantId: string,
  eventShare?: string,
) {
  const pgSettings: Record<string, string> = {
    role: roleInTenant(claims, tenantId),
    'jwt.claims.tenant_id': tenantId,
    'jwt.claims.user_id': '',
    'jwt.claims.email': '',
    'jwt.claims.my_person_ids': '{}',
    'jwt.claims.my_tenant_ids': '{}',
    'jwt.claims.my_cohort_ids': '{}',
    'jwt.claims.my_couple_ids': '{}',
  };

  if (claims) {
    for (const [key, value] of Object.entries(claims)) {
      if (key !== 'tenant_id') {
        pgSettings[`jwt.claims.${key}`] = Array.isArray(value)
          ? `{${value.join(',')}}`
          : String(value);
      }
    }
  }

  pgSettings['jwt.claims.shared.event_token'] =
    eventShare && /^(?:\d{1,18}|[A-Za-z0-9_-]{32})$/.test(eventShare) ? eventShare : '';

  return pgSettings;
}

const tenantConfigs: Record<string, TenantConfig> = {
  1: olympConfig,
  2: kometaConfig,
  3: starletConfig,
  4: kometaConfig,
};

function snapshotTenant({
  id, name, features, enableRegistration, lockEventsByDefault, useTrainerInitials,
  origins, accent_light, accent_dark,
}: ITenantsResult) {
  return {
    id,
    name,
    origin: origins[0] ? `https://${origins[0]}` : undefined,
    accent_light,
    accent_dark,
    origins,
    config: tenantConfigs[id],
    enableRegistration,
    lockEventsByDefault,
    useTrainerInitials,
    features: features.filter(Boolean).map((x) => x.toUpperCase() as TenantFeature),
  };
}

let snapshot: ReturnType<typeof snapshotTenant>[] | undefined;
let refreshAfter = 0;
let pending: Promise<void> | undefined;

export const getTenants = cache(async () => {
  if (!pending && Date.now() >= refreshAfter) {
    pending = runQuery(tenants)
      .then((rows) => {
        snapshot = rows.map(snapshotTenant);
      })
      .catch((error: unknown) => {
        if (!snapshot) throw error;
        console.error('Tenant refresh failed', error);
      })
      .finally(() => {
        if (snapshot) refreshAfter = Date.now() + 60_000;
        pending = undefined;
      });
  }
  if (!snapshot) await pending;
  return snapshot ?? [];
});

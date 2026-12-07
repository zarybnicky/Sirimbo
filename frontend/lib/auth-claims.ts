export type JwtClaims = {
  user_id: string;
  tenant_id: string;
  email: string;
  my_person_ids: string[];
  my_tenant_ids: string[];
  my_cohort_ids: string[];
  my_couple_ids: string[];
  is_system_admin: boolean;
  member_tenant_ids: string[];
  trainer_tenant_ids: string[];
  admin_tenant_ids: string[];
};

export function normalizeClaims(
  value: Record<string, unknown> | null | undefined,
): JwtClaims | null {
  if (!value) return null;

  return Object.fromEntries(
    Object.entries(value)
      .filter(([key]) => !['exp', 'iat', 'aud', 'iss'].includes(key))
      .map(([key, claim]) => [
        key,
        Array.isArray(claim)
          ? claim.map(String)
          : typeof claim === 'number'
            ? String(claim)
            : claim,
      ]),
  ) as JwtClaims;
}

export type AccessRequirements = {
  requireLoggedIn?: boolean;
  requireMember?: boolean;
  requireTrainer?: boolean;
  requireAdmin?: boolean;
  requireSystemAdmin?: boolean;
  requirePublicSite?: boolean;
  requireStarletImport?: boolean;
};

export function roleInTenant(claims: JwtClaims | null | undefined, tenantId: string) {
  if (claims?.is_system_admin) return 'system_admin';
  if (claims?.admin_tenant_ids?.includes(tenantId)) return 'administrator';
  if (claims?.trainer_tenant_ids?.includes(tenantId)) return 'trainer';
  if (claims?.member_tenant_ids?.includes(tenantId)) return 'member';
  return 'anonymous';
}

export function resolveAuth(
  claims: JwtClaims | null | undefined,
  tenantId: string,
  features: readonly (string | null)[],
) {
  const userId = claims?.user_id;
  const personIds = claims?.my_person_ids ?? [];
  const coupleIds = claims?.my_couple_ids ?? [];
  const adminTenantIds = claims?.admin_tenant_ids ?? [];
  const isLoggedIn = !!claims;
  const role = roleInTenant(claims, tenantId);
  const isSystemAdmin = role === 'system_admin';
  const isAdmin = isSystemAdmin || role === 'administrator';
  const isTrainer = isAdmin || role === 'trainer';
  const isMember = isTrainer || role === 'member';

  return {
    role,
    email: claims?.email,
    userId,
    currentTenantId: tenantId,
    allowedTenantIds: claims?.my_tenant_ids?.map(Number) ?? [],
    personIds,
    adminTenantIds,
    cohortIds: claims?.my_cohort_ids ?? [],
    coupleIds,
    isMember,
    isTrainer,
    isAdmin,
    isSystemAdmin,
    isLoggedIn,
    canAccess: (reqs: AccessRequirements) =>
      (!reqs.requireLoggedIn || isLoggedIn) &&
      (!reqs.requireMember || isMember) &&
      (!reqs.requireTrainer || isTrainer) &&
      (!reqs.requireAdmin || isAdmin) &&
      (!reqs.requireSystemAdmin || isSystemAdmin) &&
      (!reqs.requirePublicSite || features.includes('PUBLIC_SITE')) &&
      (!reqs.requireStarletImport || features.includes('STARLET_IMPORT')),
    isMyPerson: (id: string | null | undefined) => !!id && personIds.includes(id),
    isMyCouple: (id: string | null | undefined) => !!id && coupleIds.includes(id),
    canManagePerson: (person?: { tenantIds: readonly string[] } | null) =>
      isSystemAdmin ||
      (isAdmin && !!person?.tenantIds.some((id) => adminTenantIds.includes(id))),
    canCreateEvent: isTrainer,
    canManageEvent: (event: { managerPersonIds: readonly string[] }) =>
      isAdmin ||
      (isTrainer && personIds.some((id) => event.managerPersonIds.includes(id))),
    canManageTenant: (x: { tenantId: string }) =>
      isSystemAdmin || adminTenantIds.includes(x.tenantId),
    canCreateAnnouncement: isTrainer,
    canManageAnnouncement: (x: { authorId: string | null }) =>
      isAdmin || (isTrainer && x.authorId === userId),
  };
}

export type ResolvedAuth = ReturnType<typeof resolveAuth>;

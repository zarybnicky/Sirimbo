import { useAtom, useAtomValue } from 'jotai';
import { authAtom, storeRef, tenantIdAtom, useAuth } from '@/lib/auth';
import { getDevelopmentUsers, pickDevelopmentUser } from '@/lib/development-identity';
import { logInAsAction } from '@/lib/server/auth-actions.ts';
import { DevelopmentUsersDocument } from '@/graphql/CurrentUser';
import { TenantsDocument } from '@/graphql/Tenant';
import React from 'react';
import * as Collapsible from '@radix-ui/react-collapsible';
import { SelectField } from '@/ui/fields/select';
import { useAsyncCallback } from 'react-async-hook';
import { useQuery } from 'urql';
import { useRouter } from 'next/navigation';
import { ChevronDown } from 'lucide-react';
import {
  DropdownMenu,
  DropdownMenuButton,
  DropdownMenuContent,
  DropdownMenuTrigger,
} from '@/ui/dropdown';
import { buttonCls, buttonGroupCls } from '@/ui/style';
import { FormError } from '@/ui/form';

const roles = [
  { label: 'Non-member', role: 'anonymous' },
  { label: 'Member', role: 'member' },
  { label: 'Trainer', role: 'trainer' },
  { label: 'Admin', role: 'administrator' },
  { label: 'System admin', role: 'system_admin' },
];

export function TenantSelect() {
  const auth = useAuth();
  const [tenantId, switchTenant] = useAtom(tenantIdAtom);
  const isElevated = process.env.NODE_ENV === 'development' || auth.isSystemAdmin;
  const [tenants] = useQuery({
    query: TenantsDocument,
    pause: !isElevated && !auth.allowedTenantIds.some((id) => String(id) !== tenantId),
  });

  const options = React.useMemo(() => {
    return (tenants.data?.tenantsList ?? [])
      .filter(
        (x) =>
          isElevated || x.id === tenantId || auth.allowedTenantIds.includes(Number(x.id)),
      )
      .map(({ id, name }) => ({ value: id, label: name }));
  }, [tenants.data?.tenantsList, isElevated, auth.allowedTenantIds, tenantId]);

  const onChange = React.useCallback(
    (tenantId: string) => {
      if (process.env.NODE_ENV === 'production') {
        const { pathname, search, hash } = window.location;
        const params = new URLSearchParams({
          tenant: tenantId,
          from: pathname + search + hash,
        });
        window.location.assign(
          new URL(`/api/auth/handoff?${params}`, window.location.origin),
        );
      } else {
        const tenant = tenants.data?.tenantsList?.find((row) => row.id === tenantId);
        if (!tenant) return;
        switchTenant(tenant);
        storeRef.resetUrqlClient();
      }
    },
    [switchTenant, tenants.data?.tenantsList],
  );

  return (
    <>
      {(isElevated || options.length > 1) && (
        <SelectField
          className="text-neutral-12"
          onChange={onChange}
          value={tenantId}
          options={options}
          disabled={options.length === 0}
        />
      )}
      <FormError error={tenants.error} />
      {isElevated && (
        <Collapsible.Root>
          <Collapsible.Trigger
            className={buttonCls({
              variant: 'outline',
              className: 'group w-full cursor-pointer justify-between',
            })}
          >
            Přihlásit jako
            <ChevronDown className="transition-transform group-data-[state=open]:rotate-180" />
          </Collapsible.Trigger>
          <Collapsible.Content>
            <DevelopmentIdentity />
          </Collapsible.Content>
        </Collapsible.Root>
      )}
    </>
  );
}

function DevelopmentIdentity() {
  const auth = useAuth();
  const tenantId = useAtomValue(tenantIdAtom);
  const router = useRouter();
  const [now] = React.useState(Date.now);

  const [candidates] = useQuery({
    query: DevelopmentUsersDocument,
    context: React.useMemo(
      () => ({
        fetchOptions: { headers: { 'x-elevated': '1', 'x-tenant-id': tenantId } },
      }),
      [tenantId],
    ),
  });

  const candidateUsers = candidates.data?.users?.nodes;
  const eligibleUsers = React.useMemo(
    () => getDevelopmentUsers(candidateUsers ?? [], tenantId, now),
    [candidateUsers, tenantId, now],
  );

  const login = useAsyncCallback(async (id: string) => {
    const result = await logInAsAction(id);
    if ('error' in result) throw new Error(result.error);
    storeRef.current.set(authAtom, result.auth);
    storeRef.resetUrqlClient();
    router.refresh();
  });

  return (
    <div className="grid gap-1 pt-1">
      {roles.map(({ label, role }) => {
        const users = eligibleUsers.filter((u) => u.role === role);
        return (
          <div key={role} className={buttonGroupCls()}>
            <button
              type="button"
              disabled={users.length === 0}
              aria-pressed={auth.role === role}
              className={buttonCls({ variant: 'outline', className: 'grow' })}
              onClick={() => {
                const user = pickDevelopmentUser(users, auth.userId);
                if (user) login.execute(user.id);
              }}
            >
              {label}
            </button>
            {users.length > 1 && (
              <DropdownMenu>
                <DropdownMenuTrigger asChild>
                  <button type="button" className={buttonCls({ variant: 'outline' })}>
                    <ChevronDown />
                  </button>
                </DropdownMenuTrigger>
                <DropdownMenuContent align="end">
                  {users.map((user) => (
                    <DropdownMenuButton
                      key={user.id}
                      onSelect={() => login.execute(user.id)}
                    >
                      <span>
                        {user.name}
                        <span className="block text-xs opacity-70">{user.email}</span>
                      </span>
                    </DropdownMenuButton>
                  ))}
                </DropdownMenuContent>
              </DropdownMenu>
            )}
          </div>
        );
      })}
      <FormError error={candidates.error || login.error} />
    </div>
  );
}

import * as React from 'react';
import { authAtom, tenantAtom } from '@/lib/auth';
import { refreshSessionAction } from '@/lib/server/auth-actions.ts';
import { useAtomValue, useStore } from 'jotai';
import { useRouter } from 'next/navigation';

export const SessionRefresher = React.memo(function SessionRefresher({
  initialSessionStale,
}: {
  initialSessionStale: boolean;
}) {
  const router = useRouter();
  const sessionPresent = !!useAtomValue(authAtom).claims;
  const store = useStore();
  const initialRefreshStarted = React.useRef(false);

  const refreshSession = React.useCallback(async () => {
    const { auth, tenant } = await refreshSessionAction();
    if (tenant && store.get(tenantAtom).id !== tenant.id) return;
    store.set(authAtom, auth);
    if (tenant) store.set(tenantAtom, tenant);
  }, [store]);

  React.useEffect(() => {
    if (!initialSessionStale || initialRefreshStarted.current) return;
    initialRefreshStarted.current = true;

    void refreshSession()
      .then(() => router.refresh())
      .catch(() => {});
  }, [initialSessionStale, refreshSession, router]);

  React.useEffect(() => {
    if (!sessionPresent) return;

    const refresh = () => {
      if (
        typeof document === 'undefined' ||
        document.visibilityState === undefined ||
        document.visibilityState === 'visible'
      ) {
        void refreshSession().catch(() => {});
      }
    };
    const interval = setInterval(refresh, 30_000);
    return () => clearInterval(interval);
  }, [refreshSession, sessionPresent]);

  return null;
});

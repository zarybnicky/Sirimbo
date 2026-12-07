'use client';

import 'core-js/actual/array/to-reversed';
import 'core-js/actual/array/to-sorted';
import 'core-js/actual/map/group-by';
import 'core-js/actual/object/group-by';
import 'core-js/actual/iterator/flat-map';

import type { TenantConfigFragment } from '@/graphql/Tenant';
import { authAtom, storeRef, tenantAtom, type RequestAuthState } from '@/lib/auth';
import { configureUrql } from '@/lib/query';
import { parseUiState, sidebarWidthAtom, uiAtom } from '@/lib/ui';
import { ConfirmProvider } from '@/ui/Confirm';
import { ErrorNotifier } from '@/ui/ErrorNotifier';
import { FillYourProfileReminder } from '@/ui/FillYourProfileReminder';
import { SessionRefresher } from '@/ui/SessionRefresher';
import { Tracking } from '@/ui/Tracking';
import { UpdateNotifier } from '@/ui/UpdateNotifier';
import { createStore, Provider as JotaiProvider, useAtomValue } from 'jotai';
import React from 'react';
import { ToastContainer } from 'react-toastify';
import { createClient, Provider as UrqlProvider } from 'urql';

export function Providers({
  children,
  initialAuth,
  initialSessionStale,
  initialTenant,
  initialUiCookie,
}: {
  children: React.ReactNode;
  initialAuth: RequestAuthState;
  initialSessionStale: boolean;
  initialTenant: TenantConfigFragment;
  initialUiCookie?: string;
}) {
  const [store] = React.useState(() => {
    const store = createStore();
    store.set(authAtom, initialAuth);
    store.set(tenantAtom, initialTenant);
    store.set(uiAtom, parseUiState(initialUiCookie));
    return store;
  });
  const [client, setClient] = React.useState(() => createClient(configureUrql()));
  const resetUrqlClient = React.useCallback(() => {
    setClient(createClient(configureUrql()));
  }, []);

  // eslint-disable-next-line react-hooks/immutability
  storeRef.current = store;
  // eslint-disable-next-line react-hooks/immutability
  storeRef.resetUrqlClient = resetUrqlClient;

  return (
    <JotaiProvider store={store}>
      <UrqlProvider value={client}>
        <ConfirmProvider>
          <Tracking />
          <UiStateStyles>{children}</UiStateStyles>
          <UpdateNotifier />
          <FillYourProfileReminder />
          <ErrorNotifier />
          <SessionRefresher initialSessionStale={initialSessionStale} />
          <ToastContainer limit={3} />
        </ConfirmProvider>
      </UrqlProvider>
    </JotaiProvider>
  );
}

function UiStateStyles({ children }: { children: React.ReactNode }) {
  const sidebarWidth = useAtomValue(sidebarWidthAtom);

  return (
    <div
      className="contents"
      style={
        sidebarWidth === null
          ? undefined
          : ({ '--sidebar-width': `${sidebarWidth}px` } as React.CSSProperties)
      }
    >
      {children}
    </div>
  );
}

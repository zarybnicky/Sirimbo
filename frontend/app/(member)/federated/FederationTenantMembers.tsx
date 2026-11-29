'use client';

import { parseAsString, useQueryState } from 'nuqs';
import { Tab, TabMenu } from '@/ui/TabMenu';
import { FederationIdWidget } from './FederationIdWidget';
import {
  MissingFederationCouples,
  MissingFederationMembers,
} from './FederationSuggestions';
import { useAuth } from '@/lib/auth';

export function FederationTenantMembers() {
  const auth = useAuth();
  const [tab, setTab] = useQueryState(
    'tab',
    parseAsString.withOptions({ history: 'push' }),
  );
  if (!auth.isAdmin) return null;
  return (
    <TabMenu selected={tab} onSelect={setTab}>
      <Tab id="csts" title="ČSTS IDT" requireAdmin>
        <FederationIdWidget federation="csts" />
      </Tab>
      <Tab id="wdsf" title="WDSF MIN" requireAdmin>
        <FederationIdWidget federation="wdsf" />
      </Tab>
      <Tab id="members" title="Doplnit členy z ČSTS" requireAdmin>
        <MissingFederationMembers />
      </Tab>
      <Tab id="couples" title="Doplnit páry z ČSTS" requireAdmin>
        <MissingFederationCouples />
      </Tab>
    </TabMenu>
  );
}

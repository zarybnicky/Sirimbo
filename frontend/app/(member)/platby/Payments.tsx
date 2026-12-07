'use client';

import { PageHeader } from '@/ui/PageHeader';
import { Tab, TabMenu } from '@/ui/TabMenu';
import { PaymentList } from './PaymentList';
import { PaymentGroups } from './PaymentGroups';
import { TransactionList } from './TransactionList';
import { AccountList } from './AccountList';

export function Payments() {
  return (
    <>
      <PageHeader title="Platby" />
      <TabMenu queryParam="tab">
        <Tab id="info" title="Stav kreditu">
          <AccountList />
        </Tab>
        <Tab id="payments" title="Platby">
          <PaymentList />
        </Tab>
        <Tab id="groups" title="Skupiny plateb">
          <PaymentGroups />
        </Tab>
        <Tab id="transactions" title="Transakce">
          <TransactionList />
        </Tab>
      </TabMenu>
    </>
  );
}

'use client';

import { AccessEventList } from '@/ui/AccessEventList';
import { Tab, TabMenu } from '@/ui/TabMenu';
import { PageHeader } from '@/ui/PageHeader';
import { PeopleAccessOverview } from '@/ui/PeopleAccessOverview';

export function AccessCards() {
  return (
    <>
      <PageHeader title="Přístupy" />
      <TabMenu queryParam="tab">
        <Tab id="people" title="Osoby">
          <PeopleAccessOverview />
        </Tab>
        <Tab id="events" title="Přístupy" requireStarletImport>
          <AccessEventList />
        </Tab>
      </TabMenu>
    </>
  );
}

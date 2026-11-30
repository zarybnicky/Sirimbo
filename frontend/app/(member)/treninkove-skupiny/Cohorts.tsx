'use client';

import Image from '@/ui/Image';
import { CohortComparison } from './CohortComparison';
import { CohortListDocument } from '@/graphql/Cohorts';
import { cohortActions } from '@/lib/actions/cohort';
import { useActionMap } from '@/lib/actions';
import { cn } from '@/lib/cn';
import { ActionGroup } from '@/ui/ActionGroup';
import { RichTextView } from '@/ui/RichTextView';
import { PageHeader } from '@/ui/PageHeader';
import { exportCohort } from '@/ui/reports/export-cohort';
import { cardCls } from '@/ui/style';
import { useAuth } from '@/lib/auth';
import { useClient, useQuery } from 'urql';
import { Tab, TabMenu } from '@/ui/TabMenu';
import { parseAsString, useQueryState } from 'nuqs';
import { EntityLink } from '@/ui/EntityLink';

export function Cohorts() {
  const auth = useAuth();
  const [tab, setTab] = useQueryState(
    'tab',
    parseAsString.withOptions({ history: 'push' }),
  );
  const client = useClient();
  const [{ data: cohorts }] = useQuery({
    query: CohortListDocument,
    variables: {
      visible: true,
      archived: false,
      withDetails: true,
      withMembers: auth.isMember && tab === 'comparison',
    },
  });
  const cohortActionMap = useActionMap(cohortActions, cohorts?.cohortsList ?? []);

  return (
    <div className={cn(auth.isLoggedIn ? 'col-full-width p-4' : 'col-popout')}>
      <PageHeader
        title="Tréninkové skupiny"
        actions={
          auth.isTrainer
            ? [
                {
                  id: 'cohort.exportAll',
                  key: 'cohort.exportAll',
                  label: 'Export všech',
                  group: 'primary',
                  execute: () =>
                    exportCohort(client, cohorts?.cohortsList?.map((x) => x.id) || []),
                },
              ]
            : undefined
        }
      />

      <TabMenu selected={tab} onSelect={setTab}>
        <Tab id="list" title="Seznam">
          <div className={auth.isLoggedIn ? 'gap-4 lg:columns-2 xl:columns-2' : ''}>
            {cohorts?.cohortsList?.map((item) => (
              <div
                key={item.id}
                className={cardCls({ className: 'group break-inside-avoid pl-6' })}
              >
                <div className="mb-2 flex items-start justify-between gap-3">
                  <div className="flex min-w-0 items-center gap-3">
                    {item.image && (
                      <div className="relative size-20 shrink-0 overflow-hidden rounded-full">
                        <Image
                          src={item.image.url}
                          alt=""
                          fill
                          sizes="80px"
                          className="object-cover"
                        />
                      </div>
                    )}
                    <div className="min-w-0">
                      <h5 className="text-xl underline">
                        <EntityLink type="cohort" entity={item} />
                      </h5>
                      <h6 className="font-bold">{item.location}</h6>
                    </div>
                  </div>
                  <ActionGroup actions={cohortActionMap.get(item.id)!} />
                </div>

                <RichTextView
                  value={item.description
                    ?.replaceAll('&nbsp;', ' ')
                    .replaceAll('<br /> ', '')}
                />
                <div
                  className="absolute rounded-l-lg w-4 border-r border-neutral-6 shadow-xs inset-y-0 left-0"
                  style={{ backgroundColor: item.colorRgb }}
                />
              </div>
            ))}
          </div>
        </Tab>
        <Tab id="comparison" title="Porovnání" requireMember>
          <CohortComparison data={cohorts} />
        </Tab>
      </TabMenu>
    </div>
  );
}

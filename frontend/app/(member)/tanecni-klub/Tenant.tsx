'use client';

import { useState } from 'react';
import { OverviewCalendar } from '@/calendar/OverviewCalendar';
import { PeriodPicker, getPeriodRange, type PeriodValue } from '@/ui/PeriodPicker';
import { TrainerActivity } from './TrainerActivity';
import { MembershipApplicationsDocument } from '@/graphql/MembershipApplication';
import { TenantDocument } from '@/graphql/Tenant';
import { useActionMap, useActions } from '@/lib/actions';
import { locationActions } from '@/lib/actions/location';
import { tenantActions } from '@/lib/actions/tenant';
import { tenantAdministratorActions } from '@/lib/actions/tenantAdministrator';
import { tenantTrainerActions } from '@/lib/actions/tenantTrainer';
import { useAuth } from '@/lib/auth';
import { keyIsNonNull } from '@/lib/truthyFilter.ts';
import { ActionRow } from '@/ui/ActionRow';
import { DefinitionList } from '@/ui/DefinitionList';
import { Dialog, DialogContent, DialogTrigger } from '@/ui/dialog';
import { EntityLink } from '@/ui/EntityLink.tsx';
import { formatAddress, moneyFormatter, numericFullFormatter } from '@/ui/format';
import { LocationForm } from '@/ui/forms/LocationForm';
import { MembershipApplicationForm } from '@/ui/forms/MembershipApplicationForm';
import Image from '@/ui/Image';
import { PageHeader } from '@/ui/PageHeader';
import { RichTextView } from '@/ui/RichTextView';
import { badgeCls } from '@/ui/style';
import * as Collapsible from '@radix-ui/react-collapsible';
import { ChevronLeft, PinIcon } from 'lucide-react';
import Link from 'next/link';
import { useQuery } from 'urql';

export function Tenant() {
  const auth = useAuth();
  const [period, setPeriod] = useState<PeriodValue>(() => ({
    unit: 'month',
    date: new Date(),
  }));
  const range = getPeriodRange(period.unit, period.date);

  const [{ data, fetching, error }] = useQuery({
    query: TenantDocument,
    variables: {
      showInLists: auth.isAdmin ? undefined : true,
      start: range?.since.toISOString(),
      end: range?.until.toISOString(),
      withTrainerSummary: auth.isAdmin,
    },
  });
  const [{ data: applications }] = useQuery({
    query: MembershipApplicationsDocument,
    variables: { condition: { status: 'SENT' } },
    pause: !auth.isAdmin,
  });
  const actions = useActions(tenantActions, data?.tenant ?? null);
  const administratorActionMap = useActionMap(
    tenantAdministratorActions,
    data?.tenant?.tenantAdministratorsList || [],
  );
  const trainerActionMap = useActionMap(
    tenantTrainerActions,
    data?.tenant?.tenantTrainersList ?? [],
  );
  const locationActionMap = useActionMap(
    locationActions,
    data?.tenant?.locationsList ?? [],
  );

  if (!data?.tenant) return null;
  const tenant = data.tenant;

  return (
    <>
      <PageHeader title={tenant.name} actions={actions} />

      <h2 className="mt-3 mb-1 text-lg font-bold">O klubu</h2>
      {tenant.description?.trim() ? (
        <RichTextView value={tenant.description} />
      ) : auth.isAdmin ? (
        <p className="text-sm text-neutral-10">(Nevyplněno)</p>
      ) : null}

      {!!applications?.membershipApplicationsList?.length && (
        <h2 className="mt-3 mb-1 text-lg font-bold">Přihlášky k členství</h2>
      )}
      {applications?.membershipApplicationsList?.map((item) => (
        <Dialog key={item.id}>
          <DialogTrigger.Edit className="justify-start" text={`${item.firstName} ${item.lastName}`} />
          <DialogContent>
            <MembershipApplicationForm data={item} />
          </DialogContent>
        </Dialog>
      ))}

      {auth.isAdmin && (
        <section className="my-4 space-y-3" aria-busy={fetching}>
          <h2 className="text-lg font-bold">Aktivita trenérů</h2>
          <PeriodPicker name="trainer-period" value={period} onChange={setPeriod} />
          {error && (
            <p role="alert" className="text-danger-11">
              {error.message}
            </p>
          )}
          <div className="flex flex-wrap items-start gap-6">
            <TrainerActivity data={data} />
            <OverviewCalendar initialMonth={period.date} />
          </div>
        </section>
      )}

      <Collapsible.Root>
        <h2>
          <Collapsible.Trigger className="flex w-full items-center justify-between gap-2 rounded py-3 text-left text-lg font-bold hover:bg-neutral-2 focus-visible:outline-2 focus-visible:outline-accent-9 [&[data-state=open]>svg]:-rotate-90">
            <span>Trenéři ({tenant.tenantTrainersList.length})</span>
            <ChevronLeft className="size-6 shrink-0 text-neutral-12 transition-transform" />
          </Collapsible.Trigger>
        </h2>
        <Collapsible.Content className="pb-2">
          {tenant.tenantTrainersList.filter(keyIsNonNull('person')).map((item) => (
            <ActionRow key={item.id} actions={trainerActionMap.get(item.id)!}>
              <div className="grow gap-3 align-baseline flex flex-wrap justify-between text-sm">
                <EntityLink
                  type="person"
                  entity={item.person}
                  className="font-bold text-sm py-1"
                />
                {auth.isAdmin && (
                  <div className="self-end">
                    {moneyFormatter.format({
                      amount: item.memberPrice45MinAmount,
                      currency: item.currency,
                    }) || '-'}{' '}
                    {item.guestPrice45MinAmount &&
                    item.memberPrice45MinAmount !== item.guestPrice45MinAmount
                      ? `(${moneyFormatter.format({ amount: item.guestPrice45MinAmount, currency: item.currency })})`
                      : ''}
                    {' / 45min'}
                  </div>
                )}
              </div>
            </ActionRow>
          ))}
        </Collapsible.Content>
      </Collapsible.Root>
      {auth.isAdmin && (
        <Collapsible.Root>
          <h2>
            <Collapsible.Trigger className="flex w-full items-center justify-between gap-2 rounded py-3 text-left text-lg font-bold hover:bg-neutral-2 focus-visible:outline-2 focus-visible:outline-accent-9 [&[data-state=open]>svg]:-rotate-90">
              <span>Správci ({tenant.tenantAdministratorsList.length})</span>
              <ChevronLeft className="size-6 shrink-0 text-neutral-12 transition-transform" />
            </Collapsible.Trigger>
          </h2>
          <Collapsible.Content className="pb-2">
            {tenant.tenantAdministratorsList
              .filter(keyIsNonNull('person'))
              .map((item) => (
                <ActionRow key={item.id} actions={administratorActionMap.get(item.id)!}>
                  <EntityLink
                    type="person"
                    entity={item.person}
                    className="font-bold text-sm py-1"
                  />
                </ActionRow>
              ))}
          </Collapsible.Content>
        </Collapsible.Root>
      )}

      <div className="mt-4 flex flex-wrap items-baseline justify-between gap-4">
        <h2 className="mb-2 text-lg font-bold">Místa</h2>
        {auth.isAdmin && (
          <Dialog>
            <DialogTrigger.Add size="sm" />
            <DialogContent>
              <LocationForm />
            </DialogContent>
          </Dialog>
        )}
      </div>

      {tenant.locationsList.length === 0 && (
        <p className="text-sm text-neutral-10">Nejsou přidána žádná místa.</p>
      )}
      {tenant.locationsList.map((item) => (
        <ActionRow key={item.id} actions={locationActionMap.get(item.id)!}>
          <Link className="flex min-w-0 items-center gap-3" href={`/lokality/${item.id}`}>
            <span className="relative flex h-14 w-20 shrink-0 items-center justify-center overflow-hidden rounded bg-neutral-3">
              {item.coverImage ? (
                <Image
                  fill
                  src={item.coverImage.url}
                  alt=""
                  sizes="80px"
                  className="object-cover"
                />
              ) : (
                <PinIcon className="size-5 text-neutral-9" />
              )}
            </span>
            <span className="min-w-0 text-sm">
              <span className="font-bold underline">{item.name}</span>
              <span className="flex min-w-0 items-center gap-2 text-neutral-11">
                {auth.isAdmin && !item.showInLists && (
                  <span className={badgeCls({ className: 'shrink-0' })}>Skryté</span>
                )}
                <span className="truncate">{formatAddress(item.address)}</span>
              </span>
            </span>
          </Link>
        </ActionRow>
      ))}

      {auth.isAdmin && (
        <>
          <h2 className="mt-2 text-lg font-bold">Detaily</h2>
          <DefinitionList
            items={{
              ID: tenant.id,
              Vytvořeno: tenant.createdAt
                ? numericFullFormatter.format(new Date(tenant.createdAt))
                : '—',
              Členové: tenant.memberships.totalCount,
              Trenéři: tenant.trainers.totalCount,
              Správci: tenant.administrators.totalCount,
              'Bankovní účet': tenant.bankAccount,
              'ČSTS ID': tenant.cstsId,
              Domény: tenant.origins.join(', '),
              IČO: tenant.czIco,
              DIČ: tenant.czDic,
              Adresa: formatAddress(tenant.address),
              Nastavení: auth.isSystemAdmin && (
                <pre className="overflow-auto whitespace-pre-wrap wrap-anywhere">
                  {JSON.stringify(tenant.tenantSetting?.settings ?? {}, null, 2)}
                </pre>
              ),
            }}
          />
        </>
      )}
    </>
  );
}

'use client';

import { TrainerActivity } from './TrainerActivity';
import { MembershipApplicationsDocument } from '@/graphql/MembershipApplication';
import { TenantDocument, UpdateTenantDocument } from '@/graphql/Tenant';
import { useActionMap, useActions } from '@/lib/actions';
import { locationActions } from '@/lib/actions/location';
import { tenantActions } from '@/lib/actions/tenant';
import { useAuth } from '@/lib/auth';
import { ActionRow } from '@/ui/ActionRow';
import { DefinitionList } from '@/ui/DefinitionList';
import { Dialog, DialogContent, DialogTrigger } from '@/ui/dialog';
import { EditableTextArea } from '@/ui/EditableTextArea';
import { formatAddress, numericFullFormatter } from '@/ui/format';
import { LocationForm } from '@/ui/forms/LocationForm';
import { MembershipApplicationForm } from '@/ui/forms/MembershipApplicationForm';
import Image from '@/ui/Image';
import { PageHeader } from '@/ui/PageHeader';
import { Popover, PopoverContent, PopoverTrigger } from '@/ui/popover';
import { badgeCls, buttonCls } from '@/ui/style';
import { InfoIcon, PinIcon } from 'lucide-react';
import Link from 'next/link';
import { useQuery } from 'urql';

export function Tenant() {
  const auth = useAuth();
  const [{ data }] = useQuery({
    query: TenantDocument,
    variables: {
      showInLists: auth.isAdmin ? undefined : true,
    },
  });
  const [{ data: applications }] = useQuery({
    query: MembershipApplicationsDocument,
    variables: { condition: { status: 'SENT' } },
    pause: !auth.isAdmin,
  });
  const actions = useActions(tenantActions, data?.tenant ?? null);
  const locationActionMap = useActionMap(
    locationActions,
    data?.tenant?.locationsList ?? [],
  );

  if (!data?.tenant) return null;
  const tenant = data.tenant;

  return (
    <>
      <PageHeader title={tenant.name} actions={actions}>
        {auth.isAdmin && (
          <Popover>
            <PopoverTrigger className={buttonCls({ variant: 'outline', size: 'icon' })}>
              <InfoIcon />
            </PopoverTrigger>
            <PopoverContent
              align="end"
              side="bottom"
              sideOffset={6}
              className="max-w-[calc(100vw-2rem)]"
            >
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
            </PopoverContent>
          </Popover>
        )}
      </PageHeader>

      <EditableTextArea
        heading={<h2 className="text-lg font-bold">O klubu</h2>}
        mutation={UpdateTenantDocument}
        id={tenant.id}
        field="description"
        value={tenant.description}
        editable={auth.canManageTenant({ tenantId: tenant.id })}
        placeholder={auth.isAdmin ? '(Nevyplněno)' : ''}
        keepEmptyString
      />

      {!!applications?.membershipApplicationsList?.length && (
        <h2 className="mt-3 mb-1 text-lg font-bold">Přihlášky k členství</h2>
      )}
      {applications?.membershipApplicationsList?.map((item) => (
        <Dialog key={item.id}>
          <DialogTrigger.Edit
            className="justify-start"
            text={`${item.firstName} ${item.lastName}`}
          />
          <DialogContent>
            <MembershipApplicationForm data={item} />
          </DialogContent>
        </Dialog>
      ))}

      {auth.isTrainer && <TrainerActivity />}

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
    </>
  );
}

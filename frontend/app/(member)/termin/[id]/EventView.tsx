'use client';

import { formatDisciplines } from '@/lib/disciplines';
import { CampSchedule } from '@/calendar/CampSchedule';
import { CampLessonsTable } from '@/calendar/CampLessonsTable';
import { CampTrainersTable } from '@/calendar/CampTrainersTable';
import {
  EventPaymentsDocument,
  EventWithAttendanceDocument,
  type EventWithAttendanceQuery,
  UpdateEventDocument,
} from '@/graphql/Event';
import { eventActions } from '@/lib/actions/event';
import { useActions } from '@/lib/actions';
import { Layout } from '@/ui/Layout';
import { Tab, TabMenu } from '@/ui/TabMenu';
import { PageHeader } from '@/ui/PageHeader';
import { Dialog, DialogContent } from '@/ui/dialog';
import { MyRegistrationsDialog } from '@/ui/MyRegistrationsDialog';
import {
  dateTimeFormatter,
  formatEventName,
  formatEventSeriesType,
  formatEventType,
} from '@/ui/format';
import { useAuth } from '@/lib/auth';
import { useQueryState } from 'nuqs';
import { useQuery } from 'urql';
import React from 'react';
import { EditableImage } from '@/ui/EditableImage';
import { PaymentTable } from '@/app/(member)/platby/PaymentTable';
import { RichTextView } from '@/ui/RichTextView';
import { ListFormat } from '@/ui/ListFormat';
import { EntityLink, getEntityLink } from '@/ui/EntityLink';
import { DotSeparated } from '@/ui/DotSeparated';
import { useListHref } from '@/ui/ListItem';
import { EventRegistrations } from './EventRegistrations';

export function EventView({
  initialEvent,
  hasShareToken,
}: {
  initialEvent: NonNullable<EventWithAttendanceQuery['event']>;
  hasShareToken: boolean;
}) {
  const { id } = initialEvent;
  const auth = useAuth();
  const [{ data }] = useQuery({
    query: EventWithAttendanceDocument,
    variables: { id },
  });
  const event = data?.event ?? initialEvent;
  const actions = useActions(eventActions, event);
  const [signup, setSignup] = useQueryState('signup');

  const { seriesInfo } = event;

  return (
    <Layout hideTopMenuIfLoggedIn>
      {signup === '1' && (
        <Dialog open onOpenChange={() => setSignup(null)}>
          <DialogContent>
            <MyRegistrationsDialog eventId={event.id} initialPage="candidates" />
          </DialogContent>
        </Dialog>
      )}

      <div className="col-feature">
        <PageHeader
          image={
            <EditableImage
              mutation={UpdateEventDocument}
              id={id}
              field="coverImageId"
              value={event.coverImage}
              editable={auth.canManageEvent(event)}
            />
          }
          title={formatEventName(event)}
          breadcrumbLabel={
            seriesInfo && seriesInfo.length > 1
              ? `${seriesInfo.position}. ${formatEventType(event.type).toLowerCase()} z ${seriesInfo.length}`
              : formatEventType(event.type)
          }
          breadcrumbs={[
            { title: 'Události', href: useListHref('/akce', ['listSearch', 'tab']) },
            ...(event.parent ? [getEntityLink('event', event.parent)] : []),
            ...(event.seriesId
              ? [
                  {
                    title: formatEventSeriesType([event]),
                    href: `/terminy/${event.seriesId}`,
                  },
                ]
              : []),
          ]}
          subtitle={
            <div className="flex flex-col gap-2">
              <DotSeparated>
                {event.isCancelled && 'Zrušeno'}
                {dateTimeFormatter.formatRange(
                  new Date(event.since),
                  new Date(event.until),
                )}
                {formatDisciplines(event.disciplines)}
                {(event.location?.name || event.locationText) && (
                  <EntityLink type="event-location" entity={event} />
                )}
              </DotSeparated>
              <DotSeparated>
                <div>
                  <ListFormat>
                    {event.eventTrainersList
                      .flatMap((t) => t.person ?? [])
                      .map((x) => (
                        <EntityLink key={x.id} type="person" entity={x} />
                      ))}
                  </ListFormat>
                </div>
                {!!event.capacity &&
                  `Zbývá ${event.registrationInfo.remainingCapacity} míst z ${event.capacity}`}
              </DotSeparated>
            </div>
          }
          actions={actions}
          primary={
            actions.some((x) => x.id === 'event.edit')
              ? 'event.edit'
              : 'event.registrations'
          }
        />
      </div>

      <TabMenu className="col-feature" queryParam="tab">
        {event.description && (
          <Tab id="info" title="Info">
            <RichTextView value={event.description} />
          </Tab>
        )}

        {event.type === 'CAMP' &&
          (auth.isLoggedIn || event.hasPublicDetails || hasShareToken) && (
            <Tab id="schedule" title="Rozpis">
              <CampSchedule event={event} />
            </Tab>
          )}
        {(auth.canManageEvent(event) ||
          (auth.isLoggedIn && event.registrationInfo.registrations > 0)) && (
          <Tab
            id="registrations"
            title={`Přihlášky (${event.registrationInfo.registrations})`}
          >
            <div className="col-popout">
              <EventRegistrations event={event} />
            </div>
          </Tab>
        )}
        {auth.canManageEvent(event) && event.childEventsList.length > 0 && (
          <Tab id="lessons" title="Lekce">
            <div className="col-full-width relative">
              <CampLessonsTable id={event.id} />
            </div>
          </Tab>
        )}
        {auth.canManageEvent(event) && event.childEventsList.length > 0 && (
          <Tab id="trainers" title="Trenéři">
            <div className="col-full-width relative">
              <CampTrainersTable id={event.id} />
            </div>
          </Tab>
        )}
        {auth.canManageEvent(event) &&
          [event, ...event.childEventsList].some((e) => e.paymentsList.length > 0) && (
            <Tab id="payments" title="Platby">
              <div className="col-popout">
                <EventPayments id={event.id} />
              </div>
            </Tab>
          )}
      </TabMenu>
    </Layout>
  );
}

const EventPayments = React.memo(function EventPayments({ id }: { id: string }) {
  const [{ data, fetching, error }] = useQuery({
    query: EventPaymentsDocument,
    variables: { id },
  });

  const event = data?.event;
  const payments = event
    ? [event, ...event.childEventsList].flatMap((e) => e.paymentsList)
    : [];

  return <PaymentTable payments={payments} busy={fetching} error={error} />;
});

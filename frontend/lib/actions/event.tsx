import {
  type EventRegistrationFragment,
  type EventWithTrainerFragment,
  UpdateEventDocument,
} from '@/graphql/Event';
import { type ActionContext, defineActions } from '@/lib/actions';
import { AttendanceStats } from '@/ui/AttendanceStats';
import { EventForm } from '@/ui/event-form/EventForm';
import { AddToEventScheduleForm } from '@/ui/forms/AddToEventScheduleForm';
import { CloneCampForm } from '@/ui/forms/CloneCampForm';
import { DeleteEventForm } from '@/ui/forms/DeleteEventForm';
import { EditEventDescriptionForm } from '@/ui/forms/EditEventDescriptionForm';
import { MyRegistrationsDialog } from '@/ui/MyRegistrationsDialog';
import { exportEventParticipants } from '@/ui/reports/export-event-participants';
import { exportEventRegistrations } from '@/ui/reports/export-event-registrations';
import { format } from 'date-fns';
import {
  CalendarDays,
  CalendarPlus,
  CheckSquare,
  Copy,
  GitBranch,
  NotebookPen,
  Pencil,
  Share2,
  Square,
  Trash2,
  UserPlus,
} from 'lucide-react';

const preventDefault = (e: Event) => e.preventDefault();

export const eventRegistrationActions = defineActions<
  EventRegistrationFragment & {
    event: EventWithTrainerFragment;
  }
>()([
  {
    id: 'eventRegistration.edit',
    label: 'Upravit přihlášku',
    icon: Pencil,
    visible: ({ auth, item }) =>
      auth.canManageEvent(item.event) ||
      auth.isMyPerson(item.personId) ||
      auth.isMyCouple(item.coupleId),
    render: ({ item }) => (
      <MyRegistrationsDialog eventId={item.event.id} initialRegistrationId={item.id} />
    ),
  },
]);

export const eventActions = defineActions<EventWithTrainerFragment>()([
  {
    id: 'event.registrations',
    group: 'primary',
    label: ({ auth, item }) =>
      auth.canManageEvent(item)
        ? `Přihlášky (${item.registrationInfo.registrations})`
        : !auth.isLoggedIn || !item.registrationInfo.my
          ? 'Přihlásit'
          : 'Moje přihlášky',
    variant: ({ auth }) => (auth.isMember ? 'outline' : 'primary'),
    icon: UserPlus,
    visible: ({ auth, item }) =>
      auth.canManageEvent(item) ||
      item.registrationInfo.my ||
      item.registrationInfo.canRegister,
    render: ({ item }) => <MyRegistrationsDialog eventId={item.id} />,
  },
  {
    id: 'event.edit',
    group: 'primary',
    label: 'Upravit',
    icon: Pencil,
    visible: ({ auth, item }) => auth.canManageEvent(item),
    render: ({ item }) => <EventForm event={item} />,
    dialogProps: {
      className: 'sm:max-w-xl',
      onOpenAutoFocus: preventDefault,
    },
  },
  {
    id: 'event.showInCalendar',
    visible: ({ router }) => router.pathname !== '/rozpis',
    label: 'Zobrazit v kalendáři',
    icon: CalendarDays,
    href: ({ item }) => {
      const date = format(new Date(item.since), 'yyyy-MM-dd');
      const agenda = `v=agenda&date=${date}#event-${item.id}`;
      return item.parentId
        ? `/termin/${item.parentId}?tab=schedule&my=false&${agenda}`
        : `/rozpis?${agenda}`;
    },
  },
  {
    id: 'event.clone',
    label: 'Duplikovat soustředění',
    icon: Copy,
    requireAdmin: true,
    visible: ({ item }) => item.type === 'CAMP',
    render: ({ item }) => <CloneCampForm id={item.id} since={item.since} />,
  },
  {
    id: 'event.editDescription',
    label: 'Upravit dlouhý popis',
    icon: NotebookPen,
    visible: ({ auth, item }) => auth.canManageEvent(item),
    render: ({ item }) => <EditEventDescriptionForm id={item.id} />,
    dialogProps: {
      className: 'sm:max-w-xl',
    },
  },
  {
    id: 'event.share',
    label: 'Sdílet program',
    icon: Share2,
    visible: ({ auth, item }) => auth.canManageEvent(item),
    load: () => import('@/ui/EventShareDialog'),
  },
  {
    id: 'event.toggleCancelled',
    label: ({ item }) => (item.isCancelled ? 'Zrušeno' : 'Zrušit termín'),
    icon: ({ item }: ActionContext<EventWithTrainerFragment>) =>
      item.isCancelled ? CheckSquare : Square,
    visible: ({ auth, item }) => auth.canManageEvent(item),
    execute: async ({ item, mutate }) => {
      await mutate(UpdateEventDocument, {
        id: item.id,
        patch: { isCancelled: !item.isCancelled },
      });
    },
  },
  {
    id: 'event.attendance',
    label: 'Docházka',
    primaryOnly: true,
    primaryContent: ({ item }) => (
      <AttendanceStats stats={item.stats} className="h-7 rounded-none border-0" />
    ),
    visible: ({ auth, item }) => auth.canManageEvent(item),
    href: ({ item }) => `/termin/${item.id}?tab=registrations`,
  },
  {
    id: 'event.addToEventSchedule',
    label: 'Přidat do rozpisu události',
    icon: CalendarPlus,
    visible: ({ item, auth }) => auth.canManageEvent(item) && !item.parentId,
    render: ({ item }) => <AddToEventScheduleForm eventId={item.id} />,
  },
  {
    id: 'event.detachFromParent',
    label: 'Vyjmout z programu',
    icon: GitBranch,
    visible: ({ item, auth }) => auth.canManageEvent(item) && !!item.parentId,
    confirm: {
      description: 'Opravdu chcete událost vyjmout z programu?',
      confirmationText: 'Vyjmout termín',
    },
    execute: async ({ item, mutate }) => {
      await mutate(UpdateEventDocument, { id: item.id, patch: { parentId: null } });
    },
  },
  {
    id: 'event.detachFromSeries',
    label: 'Oddělit ze série',
    icon: GitBranch,
    visible: ({ item, auth }) => auth.canManageEvent(item) && !!item.seriesId,
    confirm: {
      description: 'Opravdu chcete událost odebrat ze série?',
      confirmationText: 'Oddělit termín',
    },
    execute: async ({ item, mutate }) => {
      await mutate(UpdateEventDocument, { id: item.id, patch: { seriesId: null } });
    },
  },
  {
    id: 'event.delete',
    label: 'Odstranit událost',
    icon: Trash2,
    variant: 'danger',
    visible: ({ auth, item }) => auth.canManageEvent(item),
    render: ({ item }) => <DeleteEventForm id={item.id} name={item.name ?? 'Událost'} />,
  },
  {
    id: 'event.exportParticipants',
    label: 'Export přihlášených',
    visible: ({ auth, item }) => auth.canManageEvent(item),
    execute: async ({ item, client }) => {
      await exportEventParticipants(client, item.id);
    },
  },
  {
    id: 'event.exportRegistrations',
    label: 'Export přihlášek',
    visible: ({ auth, item }) => auth.canManageEvent(item),
    execute: async ({ item, client }) => {
      await exportEventRegistrations(client, item.id);
    },
  },
]);

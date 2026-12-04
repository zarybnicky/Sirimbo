import { EventRegistrationsExportDocument } from '@/graphql/Event';
import { compareText } from '@/lib/compare';
import { formatEventName, fullDateFormatter } from '@/ui/format';
import { Workbook } from 'exceljs';
import { executeGraphql } from '@/lib/server/graphql';

export async function GET(
  _request: Request,
  { params }: { params: Promise<{ id: string }> },
) {
  const { id } = await params;
  const { event } = await executeGraphql(EventRegistrationsExportDocument, { id });
  if (!event) return new Response('Událost nenalezena', { status: 404 });

  const workbook = new Workbook();
  const registrations = workbook.addWorksheet('Přihlášky');
  const participants = workbook.addWorksheet('Účastníci');

  const lessonTrainers = new Map<string, string>();
  for (const trainer of event.eventTrainersList ?? []) {
    if (trainer.lessonsOffered !== 0) {
      lessonTrainers.set(trainer.personId, trainer.person?.name ?? '?');
    }
  }
  for (const registration of event.registrationsList) {
    for (const request of registration.lessonRequestsList) {
      if (request.trainer?.personId) {
        lessonTrainers.set(request.trainer.personId, request.trainer.person?.name ?? '?');
      }
    }
  }
  const columns = [
    { header: 'Partner', key: 'man' },
    { header: 'Partnerka', key: 'woman' },
    { header: 'Datum přihlášení', key: 'registered' },
    { header: 'Poznámka', key: 'note' },
  ];
  for (const [key, header] of lessonTrainers) {
    columns.push({ header, key });
  }
  registrations.columns = columns;

  const rows: { [k: string]: string }[] = [];
  for (const x of event.registrationsList) {
    const row: { [key: string]: string } = {
      man: x.person?.name || x.couple?.man?.name || '',
      woman: x.couple?.woman?.name || '',
      registered: fullDateFormatter.format(new Date(x.createdAt)),
      note: x.note || '',
    };
    for (const request of x.lessonRequestsList) {
      const trainerId = request.trainer?.personId;
      if (trainerId) {
        row[trainerId] = String(Number(row[trainerId] ?? 0) + request.lessonCount);
      }
    }
    rows.push(row);
  }
  registrations.addRows(rows.toSorted((a, b) => compareText(a.man!, b.man!)));

  participants.columns = [
    { header: 'Jméno', key: 'firstName' },
    { header: 'Přijmení', key: 'lastName' },
    { header: 'Rodné číslo', key: 'birthNumber' },
    { header: 'Datum narození', key: 'birthDate' },
    { header: 'Telefon', key: 'phone' },
    { header: 'E-mail', key: 'email' },
    { header: 'Skupiny', key: 'cohorts' },
  ];

  for (const { person: x } of event.registrations.nodes) {
    if (!x) continue;
    participants.addRow({
      firstName: x.firstName,
      lastName: x.lastName,
      birthNumber: x.taxIdentificationNumber,
      birthDate: x.birthDate ? fullDateFormatter.format(new Date(x.birthDate)) : '',
      phone: x.phone,
      email: x.email,
      cohorts: x.cohortMembershipsList.map((x) => x.cohort?.name).join(', '),
    });
  }

  for (const worksheet of workbook.worksheets) {
    worksheet.getRow(1).font = { bold: true };
    for (const column of worksheet.columns) {
      column.width = (column.header?.length || 0) + 10;
      column.alignment = { horizontal: 'center' };
    }
  }

  const name = formatEventName({
    ...event,
    registrations: { nodes: event.registrationsList },
  });
  const buf = await workbook.xlsx.writeBuffer();
  return new Response(new Uint8Array(buf), {
    headers: {
      'Content-Type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
      'Content-Disposition': `attachment; filename*=UTF-8''${encodeURIComponent(name + '.xlsx')}`,
      'Cache-Control': 'private, no-store',
    },
  });
}

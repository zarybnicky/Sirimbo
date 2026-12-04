import { PersonListDocument } from '@/graphql/Person';
import { compareText } from '@/lib/compare';
import { fullDateFormatter } from '@/ui/format';
import { Workbook } from 'exceljs';
import { CohortListDocument } from '@/graphql/Cohorts';
import { executeGraphql } from '@/lib/server/graphql';

export async function GET(request: Request) {
  const search = new URL(request.url).searchParams;
  const ids = search.getAll('id');
  const all = search.get('all') === 'true';
  const { cohortsList } = await executeGraphql(CohortListDocument, {
    visible: all || ids.length > 0 ? undefined : true,
    archived: all || ids.length > 0 ? undefined : false,
  });
  const cohorts =
    ids.length > 0
      ? (cohortsList ?? []).filter((cohort) => ids.includes(cohort.id))
      : (cohortsList ?? []);
  const name = cohorts.length === 1 ? cohorts[0]!.name : 'Všechny skupiny';
  const data =
    cohorts.length > 0
      ? await executeGraphql(PersonListDocument, {
          condition: {
            membership: {
              state: 'CURRENT',
              inCohorts: cohorts.map((cohort) => cohort.id),
            },
          },
        })
      : undefined;
  const workbook = new Workbook();
  const worksheet = workbook.addWorksheet(name);

  worksheet.columns = [
    { header: 'Jméno', key: 'firstName' },
    { header: 'Přijmení', key: 'lastName' },
    { header: 'Rodné číslo', key: 'birthNumber' },
    { header: 'Datum narození', key: 'birthDate' },
    { header: 'Telefon', key: 'phone' },
    { header: 'E-mail', key: 'email' },
    { header: 'Skupiny', key: 'cohorts' },
  ];

  worksheet.getRow(1).font = { bold: true };
  for (const column of worksheet.columns) {
    column.width = (column?.header?.length || 0) + 10;
    column.alignment = { horizontal: 'center' };
  }

  const people = (data?.people?.nodes || []).toSorted(
    (a, b) =>
      compareText(a.lastName, b.lastName) || compareText(a.firstName, b.firstName),
  );
  for (const x of people) {
    worksheet.addRow({
      firstName: x.firstName,
      lastName: x.lastName,
      birthNumber: x.taxIdentificationNumber,
      birthDate: x.birthDate ? fullDateFormatter.format(new Date(x.birthDate)) : '',
      phone: x.phone,
      email: x.email,
      cohorts: x.cohortMembershipsList.map((x) => x.cohort?.name).join(', '),
    });
  }

  const buf = await workbook.xlsx.writeBuffer();
  return new Response(new Uint8Array(buf), {
    headers: {
      'Content-Type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
      'Content-Disposition': `attachment; filename*=UTF-8''${encodeURIComponent(name + '.xlsx')}`,
      'Cache-Control': 'private, no-store',
    },
  });
}

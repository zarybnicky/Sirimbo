import { Workbook } from 'exceljs';
import { PersonAccountsDocument } from '@/graphql/Person';
import { executeGraphql } from '@/lib/server/graphql';
import { compareText } from '@/lib/compare';

export async function GET() {
  const data = await executeGraphql(PersonAccountsDocument);
  const people = (data.people?.nodes ?? []).toSorted(
    (a, b) =>
      compareText(a.lastName, b.lastName) || compareText(a.firstName, b.firstName),
  );
  const currencies = [
    ...new Set(people.flatMap((p) => p.accountsList.map((x) => x.currency))),
  ].toSorted(compareText);
  const workbook = new Workbook();
  const worksheet = workbook.addWorksheet('Stav kreditu');
  worksheet.columns = [
    { header: 'Osoba', width: 32 },
    ...currencies.map((currency) => ({
      header: currencies.length === 1 ? 'Zůstatek' : `Zůstatek (${currency})`,
      width: 20,
      style: { numFmt: `#,##0.00 "${currency}"` },
    })),
  ];
  worksheet.getRow(1).font = { bold: true };
  worksheet.addRows(
    people.map((person) => [
      person.name,
      ...currencies.map((currency) => {
        const account = person.accountsList.find((x) => x.currency === currency);
        return account ? Number(account.balance ?? '0') : null;
      }),
    ]),
  );

  const buf = await workbook.xlsx.writeBuffer();
  return new Response(new Uint8Array(buf), {
    headers: {
      'Content-Type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
      'Content-Disposition': 'attachment; filename="Stav kreditu.xlsx"',
      'Cache-Control': 'private, no-store',
    },
  });
}

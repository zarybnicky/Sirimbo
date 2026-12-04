import { Workbook } from 'exceljs';
import { PersonPaymentsDocument } from '@/graphql/Person';
import { executeGraphql } from '@/lib/server/graphql';
import { keyIsNonNull } from '@/lib/truthyFilter';
import { describePosting } from '@/ui/format';

export async function GET(
  request: Request,
  { params }: { params: Promise<{ id: string }> },
) {
  const { id } = await params;
  const search = new URL(request.url).searchParams;
  const data = await executeGraphql(PersonPaymentsDocument, { id, withDetails: true });
  const account = data.person?.accountsList.find((x) => x.id === search.get('account'));

  if (!account) return new Response('Account not found', { status: 404 });

  const rows = (account.postingsList ?? [])
    .filter(keyIsNonNull('transaction'))
    .toSorted((a, b) =>
      b.transaction.effectiveDate.localeCompare(a.transaction.effectiveDate),
    )
    .map(({ transaction, amount }) => {
      const date = new Date(transaction.effectiveDate);
      return {
        date: new Date(Date.UTC(date.getFullYear(), date.getMonth(), date.getDate())),
        description:
          transaction.description ||
          describePosting(transaction.payment, { personId: id }) ||
          '',
        amount: Number(amount),
      };
    });

  const workbook = new Workbook();
  const worksheet = workbook.addWorksheet('Historie účtu');

  worksheet.columns = [
    { header: 'Datum', key: 'date', width: 14, style: { numFmt: 'dd.mm.yyyy' } },
    { header: 'Popis', key: 'description', width: 50 },
    {
      header: 'Částka',
      key: 'amount',
      width: 20,
      style: { numFmt: `#,##0.00 "${account.currency}"` },
    },
  ];
  worksheet.getRow(1).font = { bold: true };
  worksheet.addRows(rows);
  worksheet.addRow({});
  worksheet.addRow({
    description: 'Celkem',
    amount: {
      formula: `SUM(C2:C${rows.length + 1})`,
      result: rows.reduce((sum, row) => sum + row.amount, 0),
    },
  });

  const buffer = await workbook.xlsx.writeBuffer();
  const filename = `Historie účtu ${account.person?.name ?? account.id} (${account.currency}).xlsx`;
  return new Response(new Uint8Array(buffer), {
    headers: {
      'Content-Type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
      'Content-Disposition': `attachment; filename*=UTF-8''${encodeURIComponent(filename)}`,
      'Cache-Control': 'private, no-store',
    },
  });
}

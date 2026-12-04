import { executeGraphql } from '@/lib/server/graphql';
import { FormResponsesDocument } from '@/graphql/Crm';

export async function GET() {
  const data = await executeGraphql(FormResponsesDocument);
  const nodes = data.formResponses?.nodes ?? [];

  const { Workbook } = await import('exceljs');
  const workbook = new Workbook();
  const worksheet = workbook.addWorksheet('Zájemci');

  worksheet.columns = [
    { header: 'Jméno', key: 'name' },
    { header: 'Přijmení', key: 'surname' },
    { header: 'E-mail', key: 'email' },
    { header: 'Telefon', key: 'phone' },
    { header: 'Narození', key: 'born' },
    { header: 'Zdroj', key: 'source' },
    { header: 'Poslední aktivita', key: 'createdAt' },
  ];

  worksheet.getRow(1).font = { bold: true };
  for (const column of worksheet.columns) {
    column.width = (column?.header?.length || 0) + 10;
    column.alignment = { horizontal: 'center' };
  }

  for (const { type, data, url, createdAt } of nodes) {
    if (type === 'Zpětná vazba, web 05/2023') continue;
    worksheet.addRow({
      name: data.name,
      surname: data.surname,
      email: data.email,
      phone: data.phone,
      born: data.yearofbirth,
      source: url,
      createdAt: createdAt ? new Date(createdAt).toISOString().slice(0, 10) : '',
    });
  }

  const buf = await workbook.xlsx.writeBuffer();
  const date = new Date().toISOString().slice(0, 10);
  return new Response(new Uint8Array(buf), {
    headers: {
      'Content-Type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
      'Content-Disposition': `attachment; filename="${date}-Zajemci.xlsx"`,
      'Cache-Control': 'private, no-store',
    },
  });
}

import { NsaExportDocument } from '@/graphql/Person';
import { compareText } from '@/lib/compare';
import { executeGraphql } from '@/lib/server/graphql';
import { stringify } from 'csv-stringify/sync';

export async function GET() {
  const data = await executeGraphql(NsaExportDocument);

  const inputs = (data.people?.nodes || [])
    .filter(
      (x) =>
        x.roles.includes('MEMBER') ||
        (x.roles.includes('TRAINER') && x.tenantTrainersList.length > 0),
    )
    .toSorted(
      (x, y) =>
        compareText(
          String(x.roles.includes('TRAINER')),
          String(y.roles.includes('TRAINER')),
        ) ||
        compareText(x.lastName, y.lastName) ||
        compareText(x.firstName, y.firstName),
    );

  const rows: Record<string, string>[] = [];
  for (const x of inputs) {
    const isTrainer = x.roles.includes('TRAINER');
    const isAthlete = x.cohortMembershipsList.some((x) => x.cohort?.isVisible);
    const isCzech = x.nationality === '203';

    if (!isTrainer && !isAthlete) continue;

    const athleteSince = x.tenantMembershipsList
      .map((y) => Date.parse(y.since))
      .reduce<number | null>(
        (min, date) => (min === null ? date : Math.min(date, min)),
        null,
      );
    const trainerSince = x.tenantTrainersList
      .map((y) => Date.parse(y.since))
      .reduce<number | null>(
        (min, date) => (min === null ? date : Math.min(date, min)),
        null,
      );

    rows.push({
      '[JMENO]': x.firstName,
      '[PRIJMENI]': x.lastName,
      '[TITUL_PRED]': x.prefixTitle,
      '[TITUL_ZA]': x.suffixTitle,
      '[RODNE_CISLO]': isCzech ? x.taxIdentificationNumber || '' : '',
      '[OBCANSTVI]':
        {
          203: 'CZE',
          348: 'HUN',
          428: 'LVA',
          440: 'LTU',
          703: 'SVK',
          705: 'SVN',
          804: 'UKR',
        }[x.nationality] || '',
      '[DATUM_NAROZENI]':
        isCzech || !x.birthDate ? '' : formatNsaDate(Date.parse(x.birthDate)),
      '[POHLAVI]': x.gender === 'MAN' ? 'M' : 'Ž',
      '[NAZEV_OBCE]': isCzech ? '' : x.address?.city || '',
      '[NAZEV_CASTI_OBCE]': isCzech ? '' : x.address?.district || '',
      '[NAZEV_ULICE]': isCzech ? '' : x.address?.street || '',
      '[CISLO_POPISNE]': isCzech ? '' : x.address?.conscriptionNumber || '',
      '[CISLO_ORIENTACNI]': isCzech ? '' : x.address?.orientationNumber || '',
      '[PSC]': isCzech ? '' : x.address?.postalCode || '',
      '[SPORTOVEC]': isAthlete ? '1' : '0',
      '[SPORTOVCEM_OD]': isAthlete ? formatNsaDate(athleteSince) : '',
      '[SPORTOVCEM_DO]': '',
      '[SPORTOVEC_CETNOST]': isAthlete ? '3' : '',
      '[SPORTOVEC_DRUH_SPORTU]': isAthlete ? '66.1' : '',
      '[SPORTOVEC_CINNOST_OD]': isAthlete ? formatNsaDate(athleteSince) : '',
      '[SPORTOVEC_CINNOST_DO]': '',
      '[SPORTOVEC_UCAST_SOUTEZE_POCET]': isAthlete ? '6' : '',
      '[TRENER]': isTrainer ? '1' : '0',
      '[TRENEREM_OD]': isTrainer ? formatNsaDate(trainerSince) : '',
      '[TRENEREM_DO]': '',
      '[TRENER_CETNOST]': isTrainer ? '3' : '',
      '[TRENER_DRUH_SPORTU]': isTrainer ? '66.1' : '',
      '[TRENER_CINNOST_OD]': isTrainer ? formatNsaDate(trainerSince) : '',
      '[TRENER_CINNOST_DO]': '',
      '[EXT_ID]': x.cstsId?.toString() || '',
    });
  }

  const buf = stringify(rows, {
    header: true,
    bom: true,
    delimiter: ';',
  });
  return new Response(buf, {
    headers: {
      'Content-Type': 'text/csv; charset=utf-8',
      'Content-Disposition': 'attachment; filename="NSA-export.csv"',
      'Cache-Control': 'private, no-store',
    },
  });
}

function formatNsaDate(dateString: number | null) {
  if (!dateString) return '';
  const date = new Date(dateString);
  return `${date.getDate()}.${date.getMonth() + 1}.${date.getFullYear()}`;
}

import { TenantRole } from '@/graphql';
import type { AnnouncementFragment, AnnouncementStatus } from '@/graphql/Announcement';
import { DotSeparated } from '@/ui/DotSeparated';
import { numericDateWithYearFormatter, numericFullFormatter } from '@/ui/format';
import { badgeCls } from '@/ui/style';
import { Paperclip } from 'lucide-react';

export const STATUS_LABEL: Partial<Record<AnnouncementStatus, string>> = {
  DRAFT: 'Koncept',
  SCHEDULED: 'Naplánováno',
  ARCHIVED: 'Archivováno',
};

const ROLE_LABEL: Record<TenantRole, string> = {
  MEMBER: 'Člen',
  TRAINER: 'Trenér',
  ADMINISTRATOR: 'Administrátor',
};

export function AnnouncementMeta({ item }: { item: AnnouncementFragment }) {
  return (
    <>
      <DotSeparated className="flex text-sm text-neutral-11">
        <time
          dateTime={item.createdAt}
          title={numericFullFormatter.format(new Date(item.createdAt))}
        >
          {numericDateWithYearFormatter.format(new Date(item.createdAt))}
        </time>
        {item.updatedAt !== null && (
          <time
            dateTime={item.updatedAt}
            title={numericFullFormatter.format(new Date(item.updatedAt))}
          >
            Upraveno
          </time>
        )}
        {item.authorName}
        {STATUS_LABEL[item.status] && (
          <span className={badgeCls({ variant: 'accent' })}>
            {STATUS_LABEL[item.status]}
          </span>
        )}
        {item.explicitAttachments.nodes.length > 0 && (
          <span className="inline-flex items-center gap-1">
            <Paperclip className="size-3.5" />
            <span>{item.explicitAttachments.nodes.length}</span>
          </span>
        )}
      {item.announcementAudiences.nodes.length > 0 && (
        <AnnouncementAudienceBadges audiences={item.announcementAudiences.nodes} />
      )}
      </DotSeparated>
    </>
  );
}

export function AnnouncementAudienceBadges({ audiences }: Readonly<{
  audiences?: {
    audienceRole: TenantRole | null;
    cohort?: {
      id: string;
      name: string;
      colorRgb: string;
    } | null;
  }[];
}>) {
  if (!audiences) return null;
  return (
    <span className="inline-flex items-center flex-wrap gap-1 text-xs text-neutral-11">
      {audiences
        .flatMap((x) => x.cohort ?? [])
        .map(({ id, name, colorRgb }) => (
          <div
            key={id}
            className="size-3 border border-neutral-6"
            title={name}
            style={{ backgroundColor: colorRgb }}
          />
        ))}

      {audiences
        .flatMap((x) => x.audienceRole ?? [])
        .map((role) => (
          <span key={role} className={badgeCls()}>
            {ROLE_LABEL[role]}
          </span>
        ))}
    </span>
  );
}

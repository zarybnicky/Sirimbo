import { TenantRole } from '@/graphql';
import { AnnouncementAudienceFragment } from '@/graphql/Announcement';
import { badgeCls } from '@/ui/style';

const ROLE_LABEL: Record<TenantRole, string> = {
  MEMBER: 'Člen',
  TRAINER: 'Trenér',
  ADMINISTRATOR: 'Administrátor',
};

interface Props {
  audiences?: AnnouncementAudienceFragment[];
}

export function AnnouncementAudienceBadges({ audiences }: Readonly<Props>) {
  if (!audiences) return null;
  return (
    <div className="flex items-center flex-wrap gap-1 text-xs text-neutral-11">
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
    </div>
  );
}

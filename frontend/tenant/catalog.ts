import type { TenantConfig } from './types';

import { config as kometaConfig } from './kometa/config';
import { config as olympConfig } from './olymp/config';
import { config as starletConfig } from './starlet/config';

export const defaultTenantId = '1';

export const tenantCatalog: Record<string, { aliases?: string[]; config: TenantConfig }> = {
  1: { aliases: ['olymp.rozpisovnik.cz'], config: olympConfig },
  2: { config: kometaConfig },
  3: { config: starletConfig },
  4: { config: kometaConfig },
};

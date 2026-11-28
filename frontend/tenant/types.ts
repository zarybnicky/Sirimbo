type TenantMetaTag = {
  name: string;
  content: string;
};

type TenantLinkTag = {
  rel: string;
  href: string;
  sizes?: string;
  color?: string;
};

type TenantOpenGraphImage = {
  url: string;
  width?: number;
  height?: number;
  alt?: string;
};

export type TenantSeoConfig = {
  titleTemplate: string;
  defaultTitle: string;
  description?: string;
  themeColor: string;
  facebook?: {
    appId: string;
  };
  additionalMetaTags?: TenantMetaTag[];
  additionalLinkTags?: TenantLinkTag[];
};

export type TenantPublicSiteConfig = {
  image: TenantOpenGraphImage;
  organization: {
    legalName: string;
    logo: string;
    email?: string;
    telephone?: string;
    sameAs?: string[];
    address?: {
      streetAddress: string;
      addressLocality: string;
      postalCode: string;
      addressCountry: string;
    };
  };
};

export type TenantConfig = {
  seo: TenantSeoConfig;
  publicSite?: TenantPublicSiteConfig;
};

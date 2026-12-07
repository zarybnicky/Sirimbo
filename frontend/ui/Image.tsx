'use client';

import NextImage, { type ImageLoaderProps } from 'next/image';
import type { ComponentProps } from 'react';

function fileImageLoader({ src, width }: ImageLoaderProps) {
  const url = new URL(src, 'http://localhost');
  url.searchParams.set('w', String(width));
  return `${url.pathname}${url.search}${url.hash}`;
}

export default function Image({
  src,
  loader = typeof src === 'string' && src.startsWith('/f/') ? fileImageLoader : undefined,
  ...props
}: ComponentProps<typeof NextImage>) {
  return <NextImage {...props} src={src} loader={loader} />;
}

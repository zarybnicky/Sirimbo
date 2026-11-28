import { ChevronRight } from 'lucide-react';
import { buttonCls, cardCls } from '@/ui/style';
import { buildId } from '@/lib/build-id';
import * as React from 'react';
import Link from 'next/link';
import { SiFacebook, SiInstagram, SiYoutube } from '@icons-pack/react-simple-icons';
import LogoCsts from './logo-csts.svg';
import LogoNsa from './logo-nsa-2026.png';
import LogoProstejov from './logo-prostejov.svg';
import LogoOlomouc from './logo-olomouc.jpg';
import LogoKraj from './logo-kraj.png';
import { useTenantConfig } from '@/lib/auth';
import LogoOnDark from './logo.webp';
import Image from '@/ui/Image';
import type { TenantLogoProps } from '@/tenant/ui';

function OlympLogoVertical(props: React.SVGProps<SVGSVGElement>) {
  return (
    <svg
      fill="currentColor"
      width={173.04}
      height={174.65}
      viewBox="0 0 45.784 46.209"
      {...props}
    >
      <path
        strokeWidth={0.352778}
        stroke="none"
        fillRule="evenodd"
        transform="translate(-89.745 -64.586)"
        d="M109.232 95.354c5.543-10.512 7.858-17.427 17.018-19.946l-.172-.273c-.028-.034-.122-.17-.15-.205-9.71.812-14.55 1.232-24.632.06-.088.141-.173.286-.257.432l.034.007c3.365.77 9.204 1.287 10.986 4.338 2.407 3.672-2.39 11.176-4.15 14.927.399.21.907.482 1.323.66"
      />
      <path
        strokeWidth={0.352778}
        stroke="none"
        fillRule="evenodd"
        transform="translate(-89.745 -64.586)"
        d="M106.503 93.757c2.18-3.608 6.454-10.567 3.993-13.92-1.603 3.314-5.832 4.087-11.817 4.227.922 3.47 4.826 7.57 7.824 9.693M111.654 70.57a1.912 1.912 0 1 1 .186 3.819 1.912 1.912 0 0 1-.186-3.82M118.026 69.589a2.393 2.393 0 1 1 .233 4.78 2.393 2.393 0 0 1-.233-4.78"
      />
      <path
        strokeWidth={0.352778}
        stroke="none"
        fillRule="evenodd"
        transform="translate(-89.745 -64.586)"
        d="M94.745 102.02h1.396v3.721h1.19v-3.72h1.41v-.962h-3.996zm4.683 3.721h1.189v-1.149l.62-.687 1.236 1.836h1.424l-1.851-2.738 1.736-1.937h-1.375l-1.79 2.024v-2.024h-1.19zm6.412-2.344c0 1.369 1.081 2.398 2.524 2.398 1.45 0 2.533-1.035 2.533-2.398 0-1.356-1.083-2.371-2.533-2.371-1.443 0-2.524 1.009-2.524 2.371zm1.215.007c0-.788.602-1.383 1.323-1.383.722 0 1.297.595 1.297 1.383 0 .789-.575 1.396-1.297 1.396-.715 0-1.323-.607-1.323-1.396zm4.65 2.338h3.173v-.995h-1.984v-3.681h-1.19zm3.42-4.676 1.73 3.2v1.476h1.182v-1.51l1.696-3.166h-1.188l-1.102 2.037-1.13-2.037zm5.223 4.676h1.062v-3.039l1.122 2.571h.776l1.121-2.571.007 3.039h1.05v-4.683h-1.298l-1.269 2.785-1.269-2.785h-1.302zm6.259 0h1.189v-1.316h.849c1.195 0 1.884-.634 1.884-1.73 0-1.043-.69-1.63-1.884-1.63h-2.038zm1.189-2.25v-1.49h.788c.521 0 .822.246.822.734 0 .493-.3.755-.822.755zm0 0"
      />
    </svg>
  );
}

export function MobileLogo({ href }: TenantLogoProps) {
  return (
    <Link href={href} aria-label="Domů" className="block p-0 m-0 size-full relative">
      <Image alt="" src={LogoOnDark} height="50" />
    </Link>
  );
}

export function DesktopLogo({ href }: TenantLogoProps) {
  return (
    <div className="relative overflow-visible min-w-26">
      <div className="w-26 h-32.5 text-white bg-accent-9 z-30 shadow-accent-9/60 shadow-lg absolute top-0 inset-x-0">
        <Link href={href} aria-label="Domů" className="block p-0 m-0 size-full relative">
          <OlympLogoVertical
            style={{
              filter: 'drop-shadow(0px 6px 6px rgba(0, 0, 0, 0.2))',
              position: 'absolute',
              left: 0,
              bottom: 0,
              width: '104px',
              height: '104px',
              color: 'white',
              fill: 'white !important',
            }}
          />
        </Link>
      </div>
    </div>
  );
}

export function SidebarLogo({ href }: TenantLogoProps) {
  return (
    <div className="hidden lg:flex">
      <Link href={href} aria-label="Domů" className="h-20 mt-3 mx-auto">
        <OlympLogoVertical className="size-full text-white fill-white!" />
      </Link>
    </div>
  );
}

export function SocialIcons() {
  return (
    <div className="flex gap-1 items-center">
      <a
        target="_blank"
        rel="noreferrer"
        href="https://www.facebook.com/tkolymp"
        aria-label="TK Olymp na Facebooku"
        className="p-1"
      >
        <SiFacebook className="text-accent-10" />
      </a>
      <a
        target="_blank"
        rel="noreferrer"
        href="https://www.instagram.com/tanecni_klub_olymp"
        aria-label="TK Olymp na Instagramu"
        className="p-1"
      >
        <SiInstagram className="text-accent-9" />
      </a>
      <a
        target="_blank"
        rel="noreferrer"
        href="https://www.youtube.com/user/TheMamcro"
        aria-label="TK Olymp na YouTube"
        className="p-1"
      >
        <SiYoutube className="text-white" />
      </a>
    </div>
  );
}

function Sponsors() {
  return (
    <div className="flex flex-wrap lg:flex-nowrap m-4 gap-4 items-center justify-center text-center text-neutral-11">
      {[
        { key: 'csts', image: LogoCsts },
        { key: 'nsa', image: LogoNsa, label: '' },
        { key: 'olomouc', image: LogoOlomouc },
        { key: 'kraj', image: LogoKraj },
        { key: 'prostejov', image: LogoProstejov, label: 'Město Prostějov' },
      ].map((x) => (
        <div key={x.key} className="grow flex lg:flex-1 flex-col items-center gap-1">
          <Image
            alt={x.label ?? ''}
            className="w-full h-auto max-w-50 max-h-30 min-h-15 object-contain"
            src={x.image}
            loading="lazy"
            fetchPriority="low"
            sizes="(min-width: 1024px) 160px, (min-width: 640px) 30vw, 50vw"
          />
          {x.label && <div className="min-w-0">{x.label}</div>}
        </div>
      ))}
    </div>
  );
}

export function Footer() {
  const { copyrightLine } = useTenantConfig();
  return (
    <footer className="col-full-width content bg-[#292524] text-white py-12">
      <div className="col-feature grid grid-cols-2 gap-2">
        <h2 className="col-span-2 text-3xl font-bold">Kontakt</h2>
        <div className="col-span-2 md:col-span-1">
          <h3 className="text-lg tracking-wide mt-2 text-accent-9 font-bold">
            Taneční klub
          </h3>

          <h4 className="text-lg mt-2 font-black">Taneční klub Olymp Olomouc</h4>

          <div>
            Jiráskova 25, 779 00 Olomouc
            <br />
            IČO: 68347286
            <br />
            <a className="underline" href="mailto:miroslav.hyza@tkolymp.cz">
              miroslav.hyza@tkolymp.cz
            </a>
          </div>

          <Link
            className={buttonCls({ size: 'lg', variant: 'outline', className: 'mt-4' })}
            href="/kontakt"
          >
            Kontaktní detaily
            <ChevronRight />
          </Link>

          <div className="my-8">
            <SocialIcons />
          </div>
        </div>

        <div className="col-span-2 md:col-span-1">
          <h3 className="text-lg tracking-wide mt-2 text-accent-9 font-bold">
            Taneční sály
          </h3>

          <h4 className="text-lg mt-2 font-black">Taneční centrum při FZŠ Holečkova</h4>

          <div>
            Holečkova 10, 779 00 Olomouc
            <br />
            (vchod brankou u zastávky Povel, škola)
          </div>

          <br />
          <h4 className="text-lg mt-2 font-black">Tělocvična Slovanského gymnázia</h4>
          <div>
            Jiřího z Poděbrad 13, 779 00 Olomouc
            <br />
            (vchod bránou z ulice U reálky)
          </div>
        </div>

        <div className={cardCls({ className: 'my-8 p-4 col-span-2' })}>
          <h2 className="text-xl text-accent-9 font-bold mb-4">Podporují nás</h2>
          <Sponsors />

          <div className="col-span-2 text-sm text-accent-12 p-2">
            Taneční klub v roce 2026 finančně podpořila Národní sportovní agentura částkou
            632.900 Kč v oblasti sportovní aktivity dětí a mládeže ve věku 4 až 19 let za
            účelem zabezpečení sportovní, tělovýchovné a organizační funkce klubu v
            souladu s platnými a registrovanými stanovami.
          </div>
        </div>

        <div className="mt-4 col-span-2 flex flex-wrap justify-between">
          <div>{copyrightLine}</div>
          <div>
            <div>Realizace: Jakub Zárybnický</div>
            <div>Verze: {buildId?.slice(0, 7)}</div>
          </div>
        </div>
      </div>
    </footer>
  );
}

import { OtpLoginDocument } from '@/graphql/CurrentUser';
import { sanitizeReturnURL } from '@/lib/sanitize';
import { executeGraphql } from '@/lib/server/graphql';
import { runQuery } from '@/lib/server/postgresql';
import { clearTenantCookie, setSessionCookie } from '@/lib/server/session';
import { buildPgSettings, getRequestContext, getRequestTenant } from '@/lib/server/tenant';
import { NextResponse, type NextRequest } from 'next/server';
import { otpDestination } from '@/lib/auth.queries';

export async function GET(request: NextRequest) {
  const { tenant } = await getRequestContext();
  let origin =
    process.env.NODE_ENV === 'development'
      ? request.nextUrl.origin
      : tenant.origin;
  if (!origin) return new Response('Missing tenant domain', { status: 503 });
  let destination = new URL('/otp/invalid', origin);
  try {
    const token = request.nextUrl.searchParams.get('token');
    if (!token) throw new Error('Missing OTP');

    const [otp] = await runQuery(otpDestination, { token });
    if (!otp) throw new Error('Invalid OTP');

    const switchingClub = otp.intent === 'tenant_handoff';
    if (switchingClub) {
      const target = await getRequestTenant(request.headers, otp.tenant_id);
      if (target.id !== otp.tenant_id) throw new Error('Wrong tenant');
      if (!target.origin) throw new Error('Missing destination origin');
      origin = target.origin;
      destination = new URL('/otp/invalid', origin);
    } else if (otp.intent === 'event_handoff') {
      if (tenant.id !== otp.tenant_id) throw new Error('Wrong tenant');
      destination = new URL(
        `/termin/${otp.event_id}?signup=1`,
        origin,
      );
    }

    const data = await executeGraphql(OtpLoginDocument, { token }, switchingClub
      ? { pgSettings: buildPgSettings(null, otp.tenant_id) }
      : undefined);
    const result = data.otpLogin?.result;
    if (!result?.jwt) throw new Error('Invalid OTP');

    if (otp.intent !== 'event_handoff') {
      destination = new URL(
        sanitizeReturnURL(request.nextUrl.searchParams.get('from'), origin) ?? '/profil',
        origin,
      );
    }
    const response = NextResponse.redirect(destination, {
      headers: { 'Referrer-Policy': 'no-referrer', 'Cache-Control': 'no-store' },
    });
    await setSessionCookie(result.jwt, response);
    if (switchingClub) {
      clearTenantCookie(request, response);
      const hostTenant = await getRequestTenant(request.headers);
      if (hostTenant.id !== otp.tenant_id) {
        response.headers.append(
          'Set-Cookie',
          `tenant_id=${otp.tenant_id}; Path=/; SameSite=Lax${process.env.NODE_ENV === 'production' ? '; Secure' : ''}`,
        );
      }
    }
    return response;
  } catch {
    if (destination.pathname !== '/otp/invalid')
      destination.searchParams.set('login', 'failed');
    return NextResponse.redirect(destination, {
      headers: { 'Referrer-Policy': 'no-referrer', 'Cache-Control': 'no-store' },
    });
  }
}

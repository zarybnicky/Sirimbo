import { OtpLoginDocument } from '@/graphql/CurrentUser';
import { sanitizeReturnURL } from '@/lib/sanitize';
import { executeGraphql } from '@/lib/server/graphql';
import { runQuery } from '@/lib/server/postgresql';
import { clearTenantCookie, setSessionCookie } from '@/lib/server/session';
import { buildPgSettings, getRequestContext, getRequestTenant } from '@/lib/server/tenant';
import { NextResponse, type NextRequest } from 'next/server';
import { otpDestination } from '@/lib/auth.queries';

const headers = { 'Referrer-Policy': 'no-referrer', 'Cache-Control': 'no-store' };

export async function GET(request: NextRequest) {
  const context = await getRequestContext();
  const { searchParams, origin: requestOrigin } = request.nextUrl;
  const origin = process.env.NODE_ENV === 'development' ? requestOrigin : context.tenant.origin ?? requestOrigin;
  let destination = new URL('/otp/invalid', origin);
  const redirect = (failed = false) => {
    if (failed && destination.pathname !== '/otp/invalid') destination.searchParams.set('login', 'failed');
    return NextResponse.redirect(destination, { headers });
  };

  try {
    const token = searchParams.get('token');
    if (!token) return redirect();
    const [otp] = await runQuery(otpDestination, { token });
    if (!otp) return redirect();

    let pgSettings = context.pgSettings;
    switch (otp.intent) {
      case 'tenant_handoff': {
        const tenant = await getRequestTenant(request.headers, otp.tenant_id);
        if (tenant.id !== otp.tenant_id) return redirect();
        destination = new URL('/otp/invalid', tenant.origin ?? requestOrigin);
        pgSettings = buildPgSettings(null, tenant.id);
        break;
      }
      case 'event_handoff':
        if (context.tenant.id !== otp.tenant_id) return redirect();
        destination = new URL(`/termin/${otp.event_id}?signup=1`, origin);
        break;
    }

    const { otpLogin } = await executeGraphql(OtpLoginDocument, { token }, { pgSettings });
    if (!otpLogin?.result?.jwt) return redirect(true);
    if (otp.intent !== 'event_handoff') {
      const from = sanitizeReturnURL(searchParams.get('from'), destination.origin);
      destination = new URL(from ?? '/profil', destination);
    }

    const response = redirect();
    await setSessionCookie(otpLogin.result.jwt, response);
    if (otp.intent === 'tenant_handoff') {
      const hostTenant = await getRequestTenant(request.headers);
      clearTenantCookie(request, response);
      if (hostTenant.id !== otp.tenant_id) {
        response.headers.append('Set-Cookie',
          `tenant_id=${otp.tenant_id}; Path=/; SameSite=Lax${process.env.NODE_ENV === 'production' ? '; Secure' : ''}`);
      }
    }
    return response;
  } catch {
    return redirect(true);
  }
}

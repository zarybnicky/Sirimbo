import type { NextRequest } from 'next/server';
import { NextResponse } from 'next/server';
import { getRequestTenant } from '@/lib/server/tenant';

export const config = {
  matcher: [
    {
      source: '/((?!_next/static|_next/image|favicon.ico).*)',
      missing: [{ type: 'cookie', key: 'tenant_id' }],
    },
  ],
};

export async function proxy(request: NextRequest) {
  const { id: tenantId } = await getRequestTenant(request.headers);
  const host = request.headers.get('x-forwarded-host') ?? request.headers.get('host');
  const hostname = host?.split(',', 1)[0]?.trim().split(':', 1)[0]?.toLowerCase() ?? request.nextUrl.hostname;

  request.cookies.set('tenant_id', tenantId);

  const response = NextResponse.next();
  response.cookies.set({
    name: 'tenant_id',
    value: tenantId,
    path: '/',
    sameSite: 'lax',
    secure: request.nextUrl.protocol === 'https:',
    domain: hostname,
    expires: Date.now() + 1000 * 60 * 60 * 24 * 365 * 10,
  });

  return response;
}

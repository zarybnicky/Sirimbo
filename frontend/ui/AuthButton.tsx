'use client';

import {
  DropdownMenu,
  DropdownMenuButton,
  DropdownMenuContent,
  DropdownMenuLabel,
  DropdownMenuLink,
  DropdownMenuTrigger,
} from '@/ui/dropdown';
import { signOut, useAuth } from '@/lib/auth';
import { useMemberMenu } from '@/lib/use-menu';
import { User as Account } from 'lucide-react';
import React from 'react';
import Link from 'next/link';

export function AuthButton() {
  const auth = useAuth();
  const { user, persons } = auth;
  const memberMenu = useMemberMenu();

  if (!auth.isLoggedIn) {
    return (
      <Link href="/login" className="flex items-center gap-2 uppercase font-bold text-sm">
        <Account className="size-4" />
        Pro členy
      </Link>
    );
  }

  return (
    <DropdownMenu>
      <DropdownMenuTrigger className="min-h-12 md:min-h-16 flex gap-2 items-center drop-shadow-sm">
        <Account className="size-4" />
        <div
          className="flex flex-col justify-center items-start"
          style={{ lineHeight: 1.3 }}
        >
          <span className="text-xs uppercase tracking-wider">Přihlášen</span>
          <span className="text-sm">{auth.email}</span>
        </div>
      </DropdownMenuTrigger>

      <DropdownMenuContent align="end">
        {persons.length === 0 ? (
          <DropdownMenuLink href="/profil">
            {user?.uEmail ?? auth.email}
          </DropdownMenuLink>
        ) : (
          persons.map(({ id, name }) => (
            <DropdownMenuLink key={id} href={`/profil?person=${id}`}>
              {name}
            </DropdownMenuLink>
          ))
        )}
        {user?.pendingApplications.map(({ id, firstName, lastName }) => (
          <DropdownMenuLink key={id} href={`/profil?person=applications&application=${id}`}>
            <span className="group-aria-[current=page]:underline">
              {firstName} {lastName} (Čeká na schválení)
            </span>
          </DropdownMenuLink>
        ))}

        <div role="separator" className="border border-b border-accent-9/20 shrink-0" />

        {memberMenu.map((item) =>
          item.type === 'separator' ? (
            <div key={item.title} role="separator" className="border border-b border-accent-9/20 shrink-0" />
          ) : item.type === 'menu' ? (
            <React.Fragment key={item.title}>
              <DropdownMenuLabel>{item.title}</DropdownMenuLabel>
              {item.children.map((item) => (
                <DropdownMenuLink key={item.href} href={item.href}>
                  {item.icon && (
                    <item.icon className="size-4 shrink-0 opacity-80" aria-hidden />
                  )}
                  {item.title}
                </DropdownMenuLink>
              ))}
            </React.Fragment>
          ) : (
            <DropdownMenuLink key={item.href} href={item.href}>
              {item.icon && (
                <item.icon className="size-4 shrink-0 opacity-80" aria-hidden />
              )}
              {item.title}
            </DropdownMenuLink>
          ),
        )}
        <DropdownMenuButton onClick={signOut}>Odhlásit se</DropdownMenuButton>
      </DropdownMenuContent>
    </DropdownMenu>
  );
}

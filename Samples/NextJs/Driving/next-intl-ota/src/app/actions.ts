'use server';

import { cookies } from 'next/headers';
import { revalidatePath } from 'next/cache';
import { refreshOtaMessages } from '@soluling/next-intl';
import { LOCALE_COOKIE, OTA_OPTIONS, PROJECT_GUID } from '../ota';

// Chooses the language: the next requests use it
export async function setLanguage(locale: string) {
  (await cookies()).set(LOCALE_COOKIE, locale, { path: '/', maxAge: 365*24*60*60 });
}

// Checks Soluling Cloud for newer translations now. False without a project GUID.
export async function checkTranslations(): Promise<boolean> {
  if (!PROJECT_GUID)
    return false;

  await refreshOtaMessages(PROJECT_GUID, null, OTA_OPTIONS);
  revalidatePath('/');
  return true;
}

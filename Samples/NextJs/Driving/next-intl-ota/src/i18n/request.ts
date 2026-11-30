// The locale and the messages of each request: the language chosen in the list (a cookie) or the
// browser's, and the messages published in Soluling Cloud over the application's own ones. The
// locale is not in the URL, so a language added only in Soluling Cloud works without a new
// release.
import { cookies, headers } from 'next/headers';
import { getRequestConfig } from 'next-intl/server';
import { loadOtaMessages, mergeMessages, type Messages } from '@soluling/next-intl';
import { LOCALE_COOKIE, OTA_OPTIONS, PROJECT_GUID } from '../ota';

// The language chosen in the list, or the first language of the browser without the region code
async function getLocale(): Promise<string> {
  const chosen = (await cookies()).get(LOCALE_COOKIE)?.value;

  if (chosen)
    return chosen;

  const accepted = (await headers()).get('accept-language') ?? '';
  return accepted.split(',')[0]?.split(';')[0]?.trim().split('-')[0] || 'en';
}

// The application's own messages of the locale, or none for a language that only Soluling Cloud has
async function getOwnMessages(locale: string): Promise<Messages | undefined> {
  try {
    return (await import(`../../messages/${locale}.json`)).default;
  } catch {
    return undefined;
  }
}

export default getRequestConfig(async () => {
  const locale = await getLocale();

  // English, the original language, under the messages of the locale, so that a message that is
  // not translated yet shows in English
  const english = await getOwnMessages('en');
  const own = (locale === 'en') ? english : mergeMessages(english, await getOwnMessages(locale));

  // original: a published translation is used only when its English text is the same as in this
  // version of the application, so that a key whose text a later version changed keeps this
  // version's own translation
  return {
    locale,
    messages: await loadOtaMessages(PROJECT_GUID, locale, own, { ...OTA_OPTIONS, original: english }),
  };
});

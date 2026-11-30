import type { OtaServerOptions } from '@soluling/next-intl';

// The GUID of the Soluling Cloud project, from .env.local. Empty: only the application's own
// messages. It is read on the server only, so it needs no NEXT_PUBLIC_ prefix.
export const PROJECT_GUID = process.env.SOLULING_PROJECT_GUID || '';

// The sample checks for newer translations once a minute. Leave revalidate out in your
// application: it then checks every 5 minutes.
export const OTA_OPTIONS: OtaServerOptions = { revalidate: 60 };

// The languages of the application's own messages. The languages published in Soluling Cloud are
// added to these in the language list.
export const BUILT_IN_LANGUAGES = ['en', 'fi', 'de', 'ja'];

// The cookie of the language chosen in the list
export const LOCALE_COOKIE = 'NEXT_LOCALE';

// The GUID of the Soluling Cloud project, from .env.local. Empty: only the application's own translations.
export const PROJECT_GUID = import.meta.env.VITE_SOLULING_PROJECT_GUID || '';

// The sample checks for newer translations on every load. Leave checkInterval out in your
// application: it then checks once a day.
export const OTA_OPTIONS = { checkInterval: 0 };

// The languages of the application's own translations, and English, the original language. The
// languages published in Soluling Cloud are added to these in the language list.
export const BUILT_IN_LANGUAGES = ['en', 'fi', 'de', 'ja'];

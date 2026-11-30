// The original messages of this version of the application, extracted with npm run extract
import en from './translations/en.json';

// The GUID of the Soluling Cloud project, from .env.local. Empty: only the application's own translations.
export const PROJECT_GUID = import.meta.env.VITE_SOLULING_PROJECT_GUID || '';

// original: a published translation is used only when its English text is the same as in this
// version of the application, so that an id whose text a later version changed keeps this version's
// own translation. The sample checks for newer translations on every load. Leave checkInterval out in
// your application: it then checks once a day.
export const OTA_OPTIONS = { original: en, checkInterval: 0 };

// The languages of the application's own translations, and English, the original language. The
// languages published in Soluling Cloud are added to these in the language list.
export const BUILT_IN_LANGUAGES = ['en', 'fi', 'de', 'ja'];

// i18next with over-the-air translations from Soluling Cloud: SolulingOtaBackend loads the
// translations published in the Soluling Cloud project, and the application's own files in
// public/locales when nothing is published or downloaded yet.
import i18next from 'i18next';
import LanguageDetector from 'i18next-browser-languagedetector';
import { initReactI18next } from 'react-i18next';
import { SolulingOtaBackend } from '@soluling/i18next';

// The GUID of the Soluling Cloud project, from .env.local. Empty: only the application's own files.
export const PROJECT_GUID = import.meta.env.VITE_SOLULING_PROJECT_GUID || '';

// The languages of the application's own files. The languages published in Soluling Cloud are
// added to these in the language list (see App.jsx), so i18next is not limited to them.
export const BUILT_IN_LANGUAGES = ['en', 'fi', 'de', 'ja'];

i18next
  .use(SolulingOtaBackend)
  .use(LanguageDetector)
  .use(initReactI18next)
  .init({
    fallbackLng: 'en',

    // fi for fi-FI: the files are named by the language
    load: 'languageOnly',

    backend: {
      projectGuid: PROJECT_GUID,

      // The application's own files: public/locales/fi.json
      loadPath: '/locales/{{lng}}.json',

      // The sample checks for newer translations on every load. Leave this out in your
      // application: it then checks once a day.
      checkInterval: 0,
    },

    // The language chosen in the list, or the browser's
    detection: {
      order: ['localStorage', 'navigator'],
      caches: ['localStorage'],
    },

    // React escapes the values itself
    interpolation: { escapeValue: false },

    // Render again when updateOtaTranslations reloads the translations
    react: { bindI18n: 'languageChanged loaded' },
  });

export default i18next;

import { createI18n } from 'vue-i18n';

// The original language
import en from './locales/en.json';

// The application's own translations. Soluling writes these files, and the ones published in
// Soluling Cloud are merged over them (see main.js).
import de from './locales/de.json';
import fi from './locales/fi.json';
import ja from './locales/ja.json';

export const STORAGE_KEY = 'language';

const messages = { en, de, fi, ja };

// The language selected by the user, or the language of the browser without the region code. Any
// language is accepted, also one that only Soluling Cloud has: its messages come over the air.
function getInitialLanguage() {
  return localStorage.getItem(STORAGE_KEY) || (navigator.language || 'en').split(/[-_]/)[0];
}

export default createI18n({
  legacy: false,
  locale: getInitialLanguage(),
  fallbackLocale: 'en',
  messages,
});

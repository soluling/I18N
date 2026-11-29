// Over-the-air translations from Soluling Cloud for vue-i18n (Vue 3). The messages published in
// Soluling Cloud are merged into the messages of vue-i18n, so a translation fix or a new language
// reaches the users without a new build:
//
//   import { createApp } from 'vue';
//   import { createI18n } from 'vue-i18n';
//   import { installOta } from '@soluling/vue-i18n';
//
//   const i18n = createI18n({ legacy: false, locale: 'fi', fallbackLocale: 'en', messages });
//   const ota = installOta(i18n, '<project GUID>');
//
//   await ota.ready;
//   createApp(App).use(i18n).mount('#app');
//
// The manifest, the browser cache, and the checks are in @soluling/ota, the over-the-air core of
// Soluling's JavaScript libraries.

import { watch } from 'vue';
import { loadOtaFile, OtaOptions, withParents } from '@soluling/ota';

// The published languages, for the application's language list, so that an application needs only
// this package
export { getOtaLanguages, SOLULING_API_URL, SOLULING_CDN_URL } from '@soluling/ota';
export type { OtaOptions } from '@soluling/ota';

// The messages of a language, nested by key, as vue-i18n takes them
export type Messages = Record<string, unknown>;

// The options of loadOtaMessages and installOta: those of @soluling/ota. By default the published
// .json files are used.
export type OtaMessagesOptions = OtaOptions;

// The part of vue-i18n's composer (or legacy VueI18n) that this package uses. The locale is a ref in
// the Composition API mode (legacy: false) and a string in the legacy mode.
interface Composer
{
  locale: string | { value: string };
  mergeLocaleMessage(locale: string, message: Messages): void;
}

// The part of the instance that createI18n returns
interface I18n
{
  global: Composer;
}

function getLocale(composer: Composer): string
{
  let locale = composer.locale;
  return (typeof locale === 'string') ? locale : locale.value;
}

function parseMessages(data: string): Messages | null
{
  try
  {
    let json = JSON.parse(data);
    return (json && (typeof json === 'object') && !Array.isArray(json)) ? json : null;
  }
  catch
  {
    return null;
  }
}

/**
 * The messages of the language published in Soluling Cloud. After the first visit, the messages
 * saved in the browser come at once, and a newer file is checked for in the background once a day
 * and used on the next load. Resolves to null when nothing is published for the language, the
 * first download fails or takes longer than timeout, or projectGuid is empty.
 *
 * @param projectGuid The GUID of the Soluling Cloud project, from its Manage page
 * @param language The language, such as fi. A language with a region, such as fi-FI, uses the
 *   file of fi when it has none of its own.
 */
export async function loadOtaMessages(
  projectGuid: string,
  language: string,
  options?: OtaMessagesOptions | null): Promise<Messages | null>
{
  let guid = (projectGuid || '').trim();

  if (!guid || !language)
    return null;

  let file = await loadOtaFile(guid, withParents([language]), {
    fileFilter: fileName => fileName.toLowerCase().endsWith('.json'),
    ...(options || {}),
  });

  return file ? parseMessages(file.data) : null;
}

export interface OtaController
{
  // Resolves when the messages of the current language are loaded. Mount the application after
  // it, so it doesn't show its own translations first and then the published ones.
  ready: Promise<void>;

  // Loads the published messages of a language into vue-i18n. Call it before switching to a
  // language, so that a language added only in Soluling Cloud has its messages when it is shown.
  load(language: string): Promise<void>;

  // Checks Soluling Cloud for newer messages of the current language now and uses them, such as
  // for a "Check for new translations" command
  update(): Promise<void>;
}

/**
 * Merges the messages published in Soluling Cloud into the messages of vue-i18n: those of the
 * current language at once, and those of a new language when the locale changes. The published
 * messages replace the application's own messages of the language; a key that the published file
 * doesn't have keeps the application's own message. Without a project GUID, nothing is loaded and
 * the application's own messages are used.
 *
 * @param i18n The instance that createI18n returns
 * @param projectGuid The GUID of the Soluling Cloud project, from its Manage page
 */
export function installOta(
  i18n: I18n,
  projectGuid: string,
  options?: OtaMessagesOptions | null): OtaController
{
  let composer = i18n.global;

  async function load(language: string, refresh = false): Promise<void>
  {
    let messages = await loadOtaMessages(projectGuid, language, { ...(options || {}), refresh });

    if (messages)
      composer.mergeLocaleMessage(language, messages);
  }

  let ready = load(getLocale(composer));

  // A locale set without load, such as by the application's own code, loads the messages too
  watch(() => getLocale(composer), language => { load(language).catch(() => undefined); });

  return {
    ready,
    load: language => load(language),
    update: () => load(getLocale(composer), true),
  };
}

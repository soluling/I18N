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
import { guardMessages, loadOtaFile, OtaFile, OtaOptions, parseJson, withParents } from '@soluling/ota';

// The published languages, for the application's language list, so that an application needs only
// this package
export { getOtaLanguages, SOLULING_API_URL, SOLULING_CDN_URL } from '@soluling/ota';
export type { OtaOptions } from '@soluling/ota';

// The messages of a language, nested by key, as vue-i18n takes them
export type Messages = Record<string, unknown>;

// The options of loadOtaMessages and installOta: those of @soluling/ota, and the guard. By default
// the published .json files are used.
export interface OtaMessagesOptions extends OtaOptions
{
  // The original messages of this version of the application. With them, a published translation is
  // used only when its original text is the same, so that a text changed in a later version but kept
  // in the same key doesn't get the translation of the new text. installOta takes the messages of
  // originalLanguage from vue-i18n. Default none for loadOtaMessages
  original?: Messages | null;

  // The language of the application's original messages, for installOta. Default vue-i18n's
  // fallbackLocale, or en
  originalLanguage?: string;

  // Compare the original texts. Default true
  guard?: boolean;
}

// The part of vue-i18n's composer (or legacy VueI18n) that this package uses. The locale and the
// fallback locale are refs in the Composition API mode (legacy: false) and values in the legacy mode.
interface Composer
{
  locale: string | { value: string };
  fallbackLocale?: unknown;
  getLocaleMessage?(locale: string): Messages;
  setLocaleMessage?(locale: string, message: Messages): void;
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

function isObject(value: unknown): value is Record<string, unknown>
{
  return !!value && (typeof value === 'object') && !Array.isArray(value);
}

// The first language of vue-i18n's fallbackLocale: 'en', ['en'], { default: ['en'] }, or a ref of one
function getFallbackLanguage(value: unknown): string | undefined
{
  if (typeof value === 'string')
    return value;

  if (Array.isArray(value))
    return (typeof value[0] === 'string') ? value[0] : undefined;

  if (isObject(value))
    return ('value' in value) ? getFallbackLanguage(value.value) : getFallbackLanguage(value.default);

  return undefined;
}

// A copy of the plain objects of messages; other values, such as compiled messages, are shared
function copyMessages(messages: Messages): Messages
{
  let result: Messages = {};

  for (let [key, value] of Object.entries(messages))
    result[key] = isObject(value) && (Object.getPrototypeOf(value) === Object.prototype) ? copyMessages(value) : value;

  return result;
}

// The messages of over merged over those of base: an object of both is merged, so that a key that
// over doesn't have keeps base's message
function mergeMessages(base: Messages, over: Messages): Messages
{
  let result: Messages = { ...base };

  for (let [key, value] of Object.entries(over))
  {
    let current = result[key];
    result[key] = (isObject(current) && isObject(value)) ? mergeMessages(current, value) : value;
  }

  return result;
}

// The published messages of a file, guarded with the application's original messages when given
function getMessages(file: OtaFile | null, original: Messages | null | undefined): Messages | null
{
  let published = file ? parseJson(file.data) : null;

  if (!published || !original)
    return published;

  return guardMessages(published, parseJson(file!.original), original);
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

  let original = ((options?.guard !== false) && options?.original) || null;

  let file = await loadOtaFile(guid, withParents([language]), {
    fileFilter: fileName => fileName.toLowerCase().endsWith('.json'),
    ...(options || {}),
    originals: !!original,
  });

  // With the original messages: a key whose original text changed is left out
  return getMessages(file, original);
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
  let canSet = !!composer.getLocaleMessage && !!composer.setLocaleMessage;

  // The application's original messages, copied before anything is merged: the messages of the
  // original language, which has no published file
  let originalLanguage = options?.originalLanguage || getFallbackLanguage(composer.fallbackLocale) || 'en';
  let originalMessages = canSet ? composer.getLocaleMessage!(originalLanguage) : null;
  let original = (options?.guard !== false) && isObject(originalMessages) && (Object.keys(originalMessages).length > 0) ?
    copyMessages(originalMessages) : null;

  // The application's own messages of each language, copied before the published ones are merged
  // into them, so that a newer published file replaces the older one: a key that the guard leaves out
  // now must not keep the message that an older file had
  let own: Record<string, Messages> = {};

  async function load(language: string, refresh = false): Promise<void>
  {
    let messages = await loadOtaMessages(projectGuid, language, { ...(options || {}), original, refresh });

    if (!messages)
      return;

    if (!canSet)
    {
      composer.mergeLocaleMessage(language, messages);
      return;
    }

    if (!(language in own))
      own[language] = copyMessages(composer.getLocaleMessage!(language) || {});

    composer.setLocaleMessage!(language, mergeMessages(own[language], messages));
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

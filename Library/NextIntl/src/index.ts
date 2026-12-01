// Over-the-air translations from Soluling Cloud for next-intl (Next.js). The messages published in
// Soluling Cloud are merged over the application's own messages in getRequestConfig, on the
// server, so a translation fix or a new language reaches the users without a new build or
// deployment:
//
//   // src/i18n/request.ts
//   import { getRequestConfig } from 'next-intl/server';
//   import { loadOtaMessages } from '@soluling/next-intl';
//
//   export default getRequestConfig(async () => {
//     const locale = ...;
//     const own = (await import(`../../messages/${locale}.json`)).default;
//
//     return { locale, messages: await loadOtaMessages('<project GUID>', locale, own) };
//   });
//
// A server has no browser storage, and one process serves many users, so the published messages
// are kept in memory: a request gets them at once, and they are checked for newer ones in the
// background once a revalidate interval. refreshOtaMessages checks at once, such as from a server
// action or a webhook. The manifest and the downloads are in @soluling/ota, the over-the-air core
// of Soluling's JavaScript libraries.

import { getPublishedLanguages, guardMessages, loadOtaFile, OtaOptions, parseJson, readManifest, withParents } from '@soluling/ota';

export { SOLULING_API_URL, SOLULING_CDN_URL } from '@soluling/ota';
export type { OtaOptions } from '@soluling/ota';

// The messages of a language, nested by namespace, as next-intl takes them
export type Messages = Record<string, unknown>;

export interface OtaServerOptions extends OtaOptions
{
  // Seconds between the checks for newer published messages. Default 300 (5 minutes)
  revalidate?: number;

  // The original messages of this version of the application, such as those of messages/en.json.
  // With them, a published translation is used only when its original text is the same, so that a
  // text changed in a later version but kept in the same key doesn't get the translation of the new
  // text. Default none: the published translations are used as they are
  original?: Messages | null;

  // Compare the original texts when original is given. Default true
  guard?: boolean;
}

// The application's original messages that the published messages are compared with, or null
function getOriginal(options?: OtaServerOptions | null): Messages | null
{
  return ((options?.guard !== false) && options?.original) || null;
}

const DEFAULT_REVALIDATE = 300;

// The published messages of a language, the original they were built from (null if none was
// published or asked for), and when they were checked
interface Entry
{
  messages: Messages | null;
  original?: Messages | null;
  time: number;
  pending?: Promise<void>;
}

interface Published
{
  messages: Messages;
  original: Messages | null;
}

// The published messages of each project and language: in memory, as a server has no browser storage
let entries = new Map<string, Entry>();

// The published languages of each project
let languageEntries = new Map<string, { languages: string[], time: number, pending?: Promise<void> }>();

function getKey(projectGuid: string, locale: string): string
{
  return `${projectGuid.toLowerCase()}:${locale.toLowerCase()}`;
}

// The staging channel of in-context editing (channel: 'staging'): every request reads the newest
// build, so a reviewer's reload after Update page shows it - nothing is kept in memory for it
function isStaging(options?: OtaServerOptions | null): boolean
{
  return options?.channel === 'staging';
}

// The key of the memory: the staging channel apart from the published files
function getStoreGuid(projectGuid: string, options?: OtaServerOptions | null): string
{
  return isStaging(options) ? `staging:${projectGuid}` : projectGuid;
}

function getRevalidate(options?: OtaServerOptions | null): number
{
  return ((options?.revalidate != null) ? options.revalidate : DEFAULT_REVALIDATE) * 1000;
}

// The published .json files, unless fileFilter chooses others
function getOptions(options: OtaServerOptions | null | undefined, refresh: boolean): OtaOptions
{
  return {
    fileFilter: fileName => fileName.toLowerCase().endsWith('.json'),
    ...(options || {}),
    cache: false,
    refresh,
    originals: !!getOriginal(options),
  };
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

function isObject(value: unknown): value is Record<string, unknown>
{
  return !!value && (typeof value === 'object') && !Array.isArray(value);
}

// The published messages over the own ones: a namespace of both is merged, so that a message that
// the published file doesn't have keeps the application's own one
export function mergeMessages(own: Messages | null | undefined, published: Messages | null | undefined): Messages
{
  let result: Messages = { ...(own || {}) };

  for (let [key, value] of Object.entries(published || {}))
  {
    let current = result[key];
    result[key] = (isObject(current) && isObject(value)) ? mergeMessages(current, value) : value;
  }

  return result;
}

async function fetchMessages(projectGuid: string, locale: string, options: OtaServerOptions | null | undefined, refresh: boolean): Promise<Published | null>
{
  let file = await loadOtaFile(projectGuid, withParents([locale]), getOptions(options, refresh));
  let messages = file ? parseMessages(file.data) : null;

  return messages ? { messages, original: parseJson(file!.original) } : null;
}

// Checks for newer published messages of a language, and keeps them. A failed check keeps the
// messages there were.
function check(projectGuid: string, locale: string, options: OtaServerOptions | null | undefined, refresh: boolean): Promise<void>
{
  let key = getKey(getStoreGuid(projectGuid, options), locale);
  let entry = entries.get(key);

  if (entry?.pending)
    return entry.pending;

  let pending = fetchMessages(projectGuid, locale, options, refresh)
    .catch(() => null)
    .then(published =>
    {
      let previous = entries.get(key);

      if (published)
        entries.set(key, { messages: published.messages, original: published.original, time: Date.now() });
      else if (refresh)
        entries.set(key, { messages: previous?.messages ?? null, original: previous?.original, time: Date.now() });
      else
        entries.set(key, { messages: null, time: Date.now() });
    });

  entries.set(key, { messages: entry?.messages ?? null, original: entry?.original, time: entry?.time ?? 0, pending });
  return pending;
}

/**
 * The messages of the locale: the ones published in Soluling Cloud over the application's own
 * messages, which keep the messages that the published file doesn't have. Call it in
 * getRequestConfig. The first call of a locale waits for the download (at most timeout); after
 * that the messages come from memory at once, and are checked for newer ones in the background
 * once a revalidate interval. Resolves to the application's own messages when nothing is
 * published for the locale, the download fails, or projectGuid is empty.
 *
 * @param projectGuid The GUID of the Soluling Cloud project, from its Manage page
 * @param locale The locale, such as fi. A locale with a region, such as fi-FI, uses the file of fi
 *   when it has none of its own.
 * @param ownMessages The application's own messages of the locale, if any
 */
export async function loadOtaMessages(
  projectGuid: string,
  locale: string,
  ownMessages?: Messages | null,
  options?: OtaServerOptions | null): Promise<Messages>
{
  let guid = (projectGuid || '').trim();

  if (!guid || !locale)
    return ownMessages || {};

  let key = getKey(getStoreGuid(guid, options), locale);
  let entry = entries.get(key);

  if (isStaging(options))
  {
    // The staging channel: the newest build on every request
    await check(guid, locale, options, true);
  }
  else if (!entry || (!entry.time && entry.pending))
  {
    // Not loaded yet: wait for it
    await check(guid, locale, options, false);
  }
  else if (Date.now() - entry.time >= getRevalidate(options))
  {
    // Old: use it now, and check in the background for the next requests
    check(guid, locale, options, true).catch(() => undefined);
  }

  let current = entries.get(key);
  let published = current?.messages;
  let original = getOriginal(options);

  // With the application's original messages: a key whose original text changed keeps the
  // application's own message
  if (published && original && current?.original)
    published = guardMessages(published, current.original, original);

  return mergeMessages(ownMessages, published);
}

/**
 * Checks Soluling Cloud for newer messages now, and keeps them for the next requests: those of the
 * locale, or of every locale loaded so far. Call it from a server action, such as for a "Check for
 * new translations" command, and then revalidatePath or router.refresh, or from a route handler
 * that a Soluling Cloud webhook calls when a build is published.
 */
export async function refreshOtaMessages(
  projectGuid: string,
  locale?: string | null,
  options?: OtaServerOptions | null): Promise<void>
{
  let guid = (projectGuid || '').trim();

  if (!guid)
    return;

  let store = getStoreGuid(guid, options).toLowerCase();
  let prefix = `${store}:`;
  let locales = locale ? [locale] : [...entries.keys()].filter(key => key.startsWith(prefix)).map(key => key.substring(prefix.length));

  await Promise.all(locales.map(id => check(guid, id, options, true)));

  languageEntries.delete(store);
}

/**
 * The languages published in Soluling Cloud for the project, such as ['de', 'fi', 'ja'], for a
 * language list that also has the languages added after the release. Kept in memory, and read
 * again once a revalidate interval. Resolves to an empty list if nothing is published or the read
 * fails.
 */
export async function getOtaLanguages(projectGuid: string, options?: OtaServerOptions | null): Promise<string[]>
{
  let guid = (projectGuid || '').trim();

  if (!guid)
    return [];

  let key = getStoreGuid(guid, options).toLowerCase();
  let entry = languageEntries.get(key);

  let read = (refresh: boolean) =>
  {
    let opts = getOptions(options, refresh);
    let timeout = (options?.timeout != null) ? options.timeout : 3000;

    let pending = readManifest(guid, opts, timeout)
      .catch(() => null)
      .then(items =>
      {
        let previous = languageEntries.get(key);
        let languages = items ? getPublishedLanguages(items, opts) : (previous?.languages ?? []);
        languageEntries.set(key, { languages, time: Date.now() });
      });

    languageEntries.set(key, { languages: entry?.languages ?? [], time: entry?.time ?? 0, pending });
    return pending;
  };

  if (isStaging(options))
    await read(true);
  else if (!entry || (!entry.time && entry.pending))
    await (entry?.pending ?? read(false));
  else if (!entry.pending && (Date.now() - entry.time >= getRevalidate(options)))
    read(true).catch(() => undefined);

  return languageEntries.get(key)?.languages ?? [];
}

// For the tests: forget the messages and languages kept in memory
export function resetOtaMessages()
{
  entries = new Map();
  languageEntries = new Map();
}

// Over-the-air (OTA) translation updates from Soluling Cloud, for any JavaScript application.
//
// The translations come from the files published in Soluling Cloud (Publish artifacts on the
// project's Manage page), so a translation fix or a new language reaches the users without a new
// build of the application. The application starts as fast as before: after the first visit it uses
// the translations saved in the browser, and checks for newer ones in the background - a newer file
// is used on the next load. On the first visit it downloads them, and if that fails or takes too
// long, the caller uses the application's own files.
//
// This package doesn't know the format of the files: it returns their text, and the package of the
// localization library parses it - @soluling/i18next for i18next, @soluling/angular for Angular's
// own localization.

// The default address of Soluling's API
export const SOLULING_API_URL = 'https://www.soluling.com/api';

// The default address of the published files on Soluling's CDN, where the manifest is read first
export const SOLULING_CDN_URL = 'https://www.soluling.com/artifacts';

// The options that choose the language
export interface LanguageOptions
{
  ingoreCountry?: boolean;    // Ignore the country part of the browser's languages. Default false
  tryAllLanguages?: boolean;  // Try all the browser's languages, not only the first one. Default true
  fallbackId?: string;        // The language to try last. Default en
  locale?: string;            // The language or languages to load, separated with semicolons. Default null: the browser's languages
  cookieName?: string;        // The cookie that stores the language. Default null: no cookie
}

export interface OtaOptions extends LanguageOptions
{
  apiUrl?: string;                            // Soluling's API, for the manifest when the CDN doesn't have it. Default https://www.soluling.com/api
  cdnUrl?: string | null;                     // The published files on Soluling's CDN, where the manifest is read first. Null reads the API only. Default https://www.soluling.com/artifacts
  timeout?: number;                           // Milliseconds to wait for the first download. Default 3000
  fileFilter?: (fileName: string) => boolean; // Which published files to use. Default: all the files of a language
  cache?: boolean;                            // Save the files in the browser (localStorage). Default true
  cacheName?: string;                         // Separates the files that one application saves, such as the namespaces of i18next. Default none
  format?: string;                            // The format of the files, such as json. A saved file of another format is not used. Default json
  checkInterval?: number;                     // Milliseconds between the background checks for newer files. Default a day; 0 checks on every load
  refresh?: boolean;                          // Download now, even if a file is saved, such as for a "Check for new translations" command. The saved file when the download fails. Default false
  originals?: boolean;                        // Also load the original file that the published file was built from (OtaFile.original), to compare the original texts with guardMessages. Default false
  channel?: OtaChannel | null;                // 'staging': read the project's staging channel for in-context editing instead of the published files. Only in a staging build of the application. Default null
}

// The staging channel of in-context editing: the files of the in-context editor's Update page, with
// the hidden ids of in-context editing, which Soluling Cloud publishes apart from the normal files
// when the project has its staging channel on. A staging build of the application reads it so that
// a reviewer sees the new translations, rendered by the application, after the page reloads:
//
// - the manifest is read from the API only (artifacts/{projectGuid}/staging/manifest), never from
//   the CDN, so the newest build is seen at once
// - every load waits for the manifest and uses the newest files, instead of using the saved ones and
//   checking in the background
// - the files are saved under their own keys, so the staging and the normal files never mix
// - the page gets window.solulingStaging = { project }, and a soluling-staging event, which tell
//   Soluling's in-context editing script to show its Update page button
//
// The API serves the staging manifest only to the project's in-context editing sites and localhost.
// Never use it in production.
export type OtaChannel = 'staging';

function isStaging(options: OtaOptions | null | undefined): boolean
{
  return options?.channel === 'staging';
}

// The project in the keys of the saved files: staging:<guid> for the staging channel
function getStoreId(projectGuid: string, options: OtaOptions | null | undefined): string
{
  return isStaging(options) ? `staging:${projectGuid}` : projectGuid;
}

// Tells Soluling's in-context editing script (incontext.js) that the page reads the staging channel
function markStaging(projectGuid: string)
{
  if (typeof window === 'undefined')
    return;

  (window as unknown as { solulingStaging?: { project: string } }).solulingStaging = { project: projectGuid };

  if ((typeof window.dispatchEvent === 'function') && (typeof CustomEvent === 'function'))
    window.dispatchEvent(new CustomEvent('soluling-staging', { detail: { project: projectGuid } }));
}

// One published file in the project's manifest (GET artifacts/{projectGuid}/manifest)
export interface ManifestItem
{
  fileName: string;
  language: string | null;
  hash: string;
  size?: number | null;
  url: string;
}

// The original file of published files, in the project's originals list
// (artifacts/{projectGuid}/originals.json). Soluling Cloud publishes the originals of the JSON
// formats of the JavaScript libraries.
export interface OriginalItem
{
  fileName: string;
  language: string | null;
  hash: string;
  url: string;
  files: string[];  // The published files built from it, as their fileName in the manifest
}

// A downloaded or saved file: its language and its text
export interface OtaFile
{
  id: string;
  data: string;

  // With the originals option: the text of the original file that the file was built from, or null
  // when there is none to compare with, such as when Soluling Cloud hasn't published one
  original?: string | null;
}

// The original of a saved file: null when Soluling Cloud has none for it
interface CachedOriginal
{
  hash: string;
  data: string;
}

// A file saved in the browser. original is undefined when it was saved without the originals option.
interface CachedFile
{
  hash: string;
  data: string;
  format: string;
  original?: CachedOriginal | null;
}

export function setCookie(name: string, value: string)
{
  // language=fi
  document.cookie = `${name}=${value}`;
}

export function getCookie(name: string): string
{
  // cookie: language=fi; other=xxx
  // return: fi
  if (typeof document === 'undefined')
    return '';

  let tag = name + '=';
  let values = decodeURIComponent(document.cookie).split(';');

  for (let value of values)
  {
    value = value.trim();

    if (value.indexOf(tag) == 0)
      return value.substring(tag.length, value.length);
  }

  return '';
}

function getBrowserLanguages(): string[]
{
  if (typeof navigator === 'undefined')
    return [];

  return navigator.languages ? [...navigator.languages] : (navigator.language ? [navigator.language] : []);
}

// The languages to try, in order: the chosen ones (cookie, locale option, or the browser's), each
// followed by its parents (de-DE -> de), and then the fallback language
export function getCandidateIds(options?: LanguageOptions | null): string[]
{
  let languages: string[] = [];
  let locale = options?.locale;

  if (options?.cookieName)
    locale = getCookie(options.cookieName) || locale;

  if (locale)
    languages = locale.split(';').filter(id => !!id);
  else if (options?.ingoreCountry)
  {
    for (let language of getBrowserLanguages())
    {
      let id = language.split('-')[0];

      if (languages.indexOf(id) == -1)
        languages.push(id);
    }
  }
  else
    languages = getBrowserLanguages();

  if (options?.tryAllLanguages === false)
    languages = languages.slice(0, 1);

  let fallbackId = (options?.fallbackId != null) ? options.fallbackId : 'en';

  if (fallbackId && (languages.indexOf(fallbackId) == -1))
    languages.push(fallbackId);

  return withParents(languages);
}

// Each language followed by its parents: de-DE, de
export function withParents(languages: string[]): string[]
{
  let result: string[] = [];

  for (let language of languages)
  {
    let parts = language.split('-');

    for (let i = parts.length; i > 0; i--)
    {
      let id = parts.slice(0, i).join('-');

      if (!result.some(existing => existing.toLowerCase() === id.toLowerCase()))
        result.push(id);
    }
  }

  return result;
}

// Translations change a few times a year: a check on every page load would only cost
const DEFAULT_CHECK_INTERVAL = 24 * 60 * 60 * 1000;

// Milliseconds the staging channel waits for its files: the page was reloaded to show them
const STAGING_TIMEOUT = 10000;

// The storage of the browser, or null where there is none (server rendering) or it is blocked
function getStorage(): Storage | null
{
  try
  {
    return (typeof localStorage !== 'undefined') ? localStorage : null;
  }
  catch
  {
    return null;
  }
}

function getCheckedKey(projectGuid: string): string
{
  return `soluling-ota:${projectGuid}:checked`;
}

// Whether the last successful check was less than interval ago
function checkedRecently(projectGuid: string, interval: number): boolean
{
  try
  {
    let last = Number(getStorage()?.getItem(getCheckedKey(projectGuid)));
    return (interval > 0) && (last > 0) && (Date.now() - last < interval);
  }
  catch
  {
    return false;
  }
}

function saveChecked(projectGuid: string)
{
  try
  {
    getStorage()?.setItem(getCheckedKey(projectGuid), String(Date.now()));
  }
  catch
  {
    // Not saved: checked again on the next load
  }
}

// soluling-ota:<guid>:fi, or soluling-ota:<guid>:fi:<cacheName>. Without a cache name, the key is
// the one that @soluling/angular has always used, so the files it saved are used.
function getCacheKey(projectGuid: string, id: string, cacheName?: string): string
{
  let key = `soluling-ota:${projectGuid}:${id.toLowerCase()}`;
  return cacheName ? `${key}:${cacheName}` : key;
}

function readCache(projectGuid: string, id: string, cacheName?: string): CachedFile | null
{
  try
  {
    let value = getStorage()?.getItem(getCacheKey(projectGuid, id, cacheName));
    return value ? JSON.parse(value) : null;
  }
  catch
  {
    return null;
  }
}

function writeCache(projectGuid: string, id: string, cacheName: string | undefined, value: CachedFile)
{
  try
  {
    getStorage()?.setItem(getCacheKey(projectGuid, id, cacheName), JSON.stringify(value));
  }
  catch
  {
    // Storage full or blocked - the file is only not saved
  }
}

// fetch with a timeout; null on failure
export function fetchText(url: string, timeout: number): Promise<string | null>
{
  let controller = (typeof AbortController !== 'undefined') ? new AbortController() : null;
  let timer = (controller && (timeout > 0)) ? setTimeout(() => controller!.abort(), timeout) : null;

  return fetch(url, controller ? { signal: controller.signal } : undefined)
    .then(response => response.ok ? response.text() : null)
    .catch(() => null)
    .finally(() =>
    {
      if (timer)
        clearTimeout(timer);
    });
}

function getFileFilter(options: OtaOptions): (fileName: string) => boolean
{
  return options.fileFilter || (() => true);
}

// The languages of the published files that the filter accepts, in the order of the manifest
export function getPublishedLanguages(items: ManifestItem[], options: OtaOptions): string[]
{
  let filter = getFileFilter(options);
  let languages: string[] = [];

  for (let item of items)
  {
    let language = item.language;

    if (language && filter(item.fileName) && !languages.some(id => id.toLowerCase() === language!.toLowerCase()))
      languages.push(language);
  }

  return languages;
}

// The published languages saved in the browser, and when they were read
interface CachedLanguages
{
  time: number;
  languages: string[];
}

function getLanguagesKey(projectGuid: string): string
{
  return `soluling-ota:${projectGuid}:languages`;
}

function readCachedLanguages(projectGuid: string): CachedLanguages | null
{
  try
  {
    let value = getStorage()?.getItem(getLanguagesKey(projectGuid));
    let cached: CachedLanguages | null = value ? JSON.parse(value) : null;
    return (cached && Array.isArray(cached.languages)) ? cached : null;
  }
  catch
  {
    return null;
  }
}

function writeCachedLanguages(projectGuid: string, languages: string[])
{
  try
  {
    getStorage()?.setItem(getLanguagesKey(projectGuid), JSON.stringify({ time: Date.now(), languages }));
  }
  catch
  {
    // Not saved: read again on the next load
  }
}

// The manifest of each project read on this page load, so that it is read only once
let manifestRequests: Record<string, Promise<ManifestItem[] | null>> = {};

// The originals list of each project read on this page load, so that it is read only once
let originalsRequests: Record<string, Promise<OriginalItem[] | null>> = {};

// For the tests: forget the manifests and the originals lists read on this page load
export function resetOta()
{
  manifestRequests = {};
  originalsRequests = {};
}

function getCdnUrl(options: OtaOptions): string | null | undefined
{
  return ((options.cdnUrl !== undefined) ? options.cdnUrl : SOLULING_CDN_URL)?.replace(/\/+$/, '');
}

// Reads the project's originals list from the CDN. Resolves to an empty list when the project has
// none - Soluling Cloud hasn't published originals for it yet - and to null when the read fails, so
// that a failure is not taken for "no originals". Read once per page load; refresh reads it again.
export function readOriginals(projectGuid: string, options: OtaOptions | null, timeout: number): Promise<OriginalItem[] | null>
{
  options = options || {};

  let staging = isStaging(options);
  let key = getStoreId(projectGuid, options).toLowerCase();

  if (options.refresh)
    delete originalsRequests[key];

  if (key in originalsRequests)
    return originalsRequests[key];

  let cdnUrl = getCdnUrl(options);

  if (!cdnUrl)
    return Promise.resolve([]);

  let controller = (typeof AbortController !== 'undefined') ? new AbortController() : null;
  let timer = (controller && (timeout > 0)) ? setTimeout(() => controller!.abort(), timeout) : null;

  // The staging channel's list changes with every Update page: never from a cache
  let init: RequestInit = {};

  if (controller)
    init.signal = controller.signal;

  if (staging)
    init.cache = 'no-store';

  let url = staging ? `${cdnUrl}/${projectGuid}/staging/originals.json` : `${cdnUrl}/${projectGuid}/originals.json`;

  let request = fetch(url, init)
    .then(response =>
    {
      if (response.status === 404)
        return [];

      return response.ok ? response.text().then(text => JSON.parse(text)) : null;
    })
    .catch(() => null)
    .then(items => Array.isArray(items) ? items as OriginalItem[] : null)
    .finally(() =>
    {
      if (timer)
        clearTimeout(timer);
    })
    .then(items =>
    {
      // Failed: a later call on this page tries again. The staging channel's list is kept only while
      // it is read, as its manifest is.
      if (!items || staging)
        delete originalsRequests[key];

      return items;
    });

  originalsRequests[key] = request;
  return request;
}

// The original of a published file: the saved one when it is still the published one, or downloaded.
// Resolves to null when Soluling Cloud has none for the file, and to undefined when reading it fails.
function loadOriginal(
  projectGuid: string,
  fileName: string,
  saved: CachedOriginal | null | undefined,
  options: OtaOptions,
  timeout: number): Promise<CachedOriginal | null | undefined>
{
  return readOriginals(projectGuid, options, timeout).then(items =>
  {
    if (!items)
      return undefined;

    let name = fileName.toLowerCase();
    let entry = items.find(i => Array.isArray(i.files) && i.files.some(f => f.toLowerCase() === name));

    if (!entry)
      return null;

    if (saved && (saved.hash === entry.hash))
      return saved;

    let found = entry;

    return fetchText(found.url, timeout).then(data => data ? { hash: found.hash, data } : undefined);
  });
}

// Reads the project's manifest: the static one on the CDN first - it costs nothing on Soluling's
// servers however many visitors the application has - and the API's when the CDN doesn't have one
// yet. Saves the published languages in the browser. Resolves to null on failure. The manifest is
// read once per page load, or, on a server, once per process; refresh reads it again.
export function readManifest(projectGuid: string, options: OtaOptions | null, timeout: number): Promise<ManifestItem[] | null>
{
  options = options || {};

  let staging = isStaging(options);
  let store = getStoreId(projectGuid, options);
  let key = store.toLowerCase();

  if (staging)
    markStaging(projectGuid);

  if (options.refresh)
    delete manifestRequests[key];

  if (key in manifestRequests)
    return manifestRequests[key];

  let apiUrl = (options.apiUrl || SOLULING_API_URL).replace(/\/+$/, '');
  let cdnUrl = getCdnUrl(options);
  let cache = options.cache !== false;
  let languageOptions = options;

  // The staging channel's manifest is in the API only: the newest build at once, for the allowed sites
  let read = staging ?
    fetchText(`${apiUrl}/artifacts/${projectGuid}/staging/manifest`, timeout) :
    (cdnUrl ? fetchText(`${cdnUrl}/${projectGuid}/manifest.json`, timeout) : Promise.resolve<string | null>(null))
      .then(text => text || fetchText(`${apiUrl}/artifacts/${projectGuid}/manifest`, timeout));

  let request = read.then(text =>
  {
    let items: ManifestItem[] | null;

    try
    {
      items = text ? JSON.parse(text) : null;
    }
    catch
    {
      items = null;
    }

    if (!Array.isArray(items))
    {
      // Failed: a later call on this page tries again
      delete manifestRequests[key];
      return null;
    }

    if (cache)
      writeCachedLanguages(store, getPublishedLanguages(items, languageOptions));

    // The staging channel changes with every Update page: kept only while it is read, so a server,
    // whose process outlives a page load, also sees the next build
    if (staging)
      delete manifestRequests[key];

    return items;
  });

  manifestRequests[key] = request;
  return request;
}

// Downloads the file of the best published language: the first candidate with a published file
// that the filter accepts, unless the browser already has that file (same hash). Resolves to the
// language and the text of its file, or null.
function downloadFile(
  projectGuid: string,
  candidates: string[],
  options: OtaOptions,
  timeout: number): Promise<OtaFile | null>
{
  let format = options.format || 'json';
  let filter = getFileFilter(options);
  let cache = options.cache !== false;
  let store = getStoreId(projectGuid, options);

  return readManifest(projectGuid, options, timeout).then(items =>
  {
    if (!items)
      return null;

    for (let id of candidates)
    {
      let item = items.find(i => i.language && (i.language.toLowerCase() === id.toLowerCase()) && filter(i.fileName));

      if (!item)
        continue;

      let cached = cache ? readCache(store, id, options.cacheName) : null;
      let saved = cached && (cached.hash === item.hash) && (cached.format === format) ? cached : null;

      if (saved && !options.originals)
      {
        saveChecked(store);
        return { id, data: saved.data };
      }

      let found = item;
      let file = saved ? Promise.resolve<string | null>(saved.data) : fetchText(found.url, timeout);

      // The original of the file, which can change without the file: a changed text whose translation
      // was not changed yet
      let original = options.originals ?
        loadOriginal(projectGuid, found.fileName, saved ? saved.original : undefined, options, timeout) :
        Promise.resolve<CachedOriginal | null | undefined>(undefined);

      return Promise.all([file, original]).then(([data, originalFile]) =>
      {
        // A failed download is checked again on the next load. With the originals option, also a
        // failed download of the original: a file saved without it would not be guarded.
        if (!data || (options.originals && (originalFile === undefined)))
          return null;

        if (cache)
        {
          let value: CachedFile = { hash: found.hash, data, format };

          if (options.originals)
            value.original = originalFile;
          else if (cached && (cached.hash === found.hash))
            value.original = cached.original;

          writeCache(store, id, options.cacheName, value);
        }

        saveChecked(store);

        return options.originals ? { id, data, original: originalFile ? originalFile.data : null } : { id, data };
      });
    }

    // Nothing of the candidate languages published: checked all the same
    saveChecked(store);
    return null;
  });
}

// The file saved in the browser for the first candidate that has one, without any check, or null
function readSavedFile(store: string, candidates: string[], options: OtaOptions): OtaFile | null
{
  if (options.cache === false)
    return null;

  let format = options.format || 'json';

  for (let id of candidates)
  {
    let cached = readCache(store, id, options.cacheName);

    if (cached && (cached.format === format))
      return options.originals ? { id, data: cached.data, original: cached.original ? cached.original.data : null } : { id, data: cached.data };
  }

  return null;
}

// The published file of the first candidate language that has one: the file saved in the browser
// at once, with a check for a newer one in the background once a checkInterval (used on the next
// load), or downloaded on the first visit. Resolves to null when nothing is published for the
// candidates, or the first download fails or takes longer than timeout: then use the
// application's own files.
export function loadOtaFile(
  projectGuid: string,
  candidates: string[],
  options?: OtaOptions | null): Promise<OtaFile | null>
{
  let opts: OtaOptions = options || {};
  let format = opts.format || 'json';
  let staging = isStaging(opts);
  let store = getStoreId(projectGuid, opts);

  // The staging channel waits longer: the page has just been reloaded to show a new build
  let timeout = (opts.timeout != null) ? opts.timeout : (staging ? STAGING_TIMEOUT : 3000);

  // The staging channel: the newest build on every load, so the reload after Update page shows it.
  // The saved file only when the download fails.
  if (staging && !opts.refresh)
    return downloadFile(projectGuid, candidates, opts, timeout).catch(() => null).then(file =>
      file || readSavedFile(store, candidates, opts));

  // Check now: read the manifest again and download a newer file, or use the saved one
  if (opts.refresh)
  {
    delete manifestRequests[store.toLowerCase()];
    delete originalsRequests[store.toLowerCase()];

    return downloadFile(projectGuid, candidates, opts, timeout).catch(() => null).then(file =>
      file || (staging ?
        readSavedFile(store, candidates, opts) :
        loadOtaFile(projectGuid, candidates, { ...opts, refresh: false, checkInterval: DEFAULT_CHECK_INTERVAL })));
  }

  // Saved before: use it now, and check for a newer one for the next load
  if (opts.cache !== false)
  {
    for (let id of candidates)
    {
      let cached = readCache(store, id, opts.cacheName);

      if (cached && (cached.format === format))
      {
        let interval = (opts.checkInterval != null) ? opts.checkInterval : DEFAULT_CHECK_INTERVAL;

        // A file saved without its original, such as by an older version of this package, gets it in
        // the background at once: until then it is not guarded
        let needsOriginal = !!opts.originals && (cached.original === undefined);

        if (needsOriginal || !checkedRecently(store, interval))
          downloadFile(projectGuid, candidates, opts, 0).catch(() => null);

        if (opts.originals)
          return Promise.resolve({ id, data: cached.data, original: cached.original ? cached.original.data : null });

        return Promise.resolve({ id, data: cached.data });
      }
    }
  }

  // Nothing saved: download it
  return downloadFile(projectGuid, candidates, opts, timeout).catch(() => null);
}

// The languages published in Soluling Cloud for the project, such as ['de', 'fi', 'ja'] - for a
// language list that also has the languages added after the release. Only the languages of the
// files that fileFilter accepts are included, and not the original language, which has no
// published file. After the first read the list comes from the browser at once, and is read again
// in the background once a checkInterval, so a newly published language is in the list on the next
// load. Resolves to an empty list if nothing is published or the read fails.
export function getOtaLanguages(
  projectGuid: string,
  options?: OtaOptions | null): Promise<string[]>
{
  let opts: OtaOptions = options || {};
  let staging = isStaging(opts);
  let timeout = (opts.timeout != null) ? opts.timeout : (staging ? STAGING_TIMEOUT : 3000);
  let interval = (opts.checkInterval != null) ? opts.checkInterval : DEFAULT_CHECK_INTERVAL;
  let cached = (opts.cache !== false) ? readCachedLanguages(getStoreId(projectGuid, opts)) : null;

  // The staging channel: the languages of the newest build, the saved list only when the read fails
  if (staging)
    return readManifest(projectGuid, opts, timeout)
      .then(items => items ? getPublishedLanguages(items, opts) : (cached ? cached.languages : []))
      .catch(() => (cached ? cached.languages : []));

  if (cached)
  {
    if ((interval <= 0) || (Date.now() - cached.time >= interval))
      readManifest(projectGuid, opts, 0).catch(() => null);

    return Promise.resolve(cached.languages);
  }

  return readManifest(projectGuid, opts, timeout)
    .then(items => items ? getPublishedLanguages(items, opts) : [])
    .catch(() => []);
}

// Guarding the published translations
//
// Soluling Cloud has one translation for each key, made for the original text that the project has
// now. When the developers change the text of a key but keep the key, a version of the application
// built before the change has the old text, and the published translation is for the new one. The
// published original file (OtaFile.original) has the original text that the published translations
// were made for: comparing it with the original that the application was built with tells which
// translations belong to this version of the application.

export interface GuardOptions
{
  // The keys of a plural have the plural category as a suffix, as in i18next: hours_one and
  // hours_other. A translation of one of them is compared with all the original forms of the plural,
  // so that a language with other forms, such as hours_few in Polish, is guarded too. Default false
  pluralKeys?: boolean;
}

const PLURAL_KEY = /^(.+)_(zero|one|two|few|many|other)$/;

function isObject(value: unknown): value is Record<string, unknown>
{
  return !!value && (typeof value === 'object') && !Array.isArray(value);
}

// The text of a message: a string, or the text of a message descriptor, such as the
// { defaultMessage, description } of React Intl's extracted file. Undefined for anything else.
function getText(value: unknown): string | undefined
{
  if (typeof value === 'string')
    return value;

  if (isObject(value))
  {
    if (typeof value.defaultMessage === 'string')
      return value.defaultMessage;

    if (typeof value.message === 'string')
      return value.message;
  }

  return undefined;
}

// An object of messages, not a message
function isContainer(value: unknown): value is Record<string, unknown>
{
  return isObject(value) && (getText(value) === undefined);
}

// A value with its messages as their text, to compare the texts of two originals
function normalize(value: unknown): unknown
{
  let text = getText(value);

  if (text !== undefined)
    return text;

  if (Array.isArray(value))
    return value.map(normalize);

  if (isObject(value))
  {
    let result: Record<string, unknown> = {};

    for (let key of Object.keys(value).sort())
      result[key] = normalize(value[key]);

    return result;
  }

  return value;
}

function sameOriginal(a: unknown, b: unknown): boolean
{
  return (a !== undefined) && (b !== undefined) && (JSON.stringify(normalize(a)) === JSON.stringify(normalize(b)));
}

// The forms of the plural base of an object: base_one, base_other, ...
function getPluralForms(value: unknown, base: string): Record<string, unknown> | undefined
{
  if (!isObject(value))
    return undefined;

  let forms: Record<string, unknown> = {};
  let found = false;

  for (let key of Object.keys(value))
  {
    let match = PLURAL_KEY.exec(key);

    if (match && (match[1] === base))
    {
      forms[match[2]] = value[key];
      found = true;
    }
  }

  return found ? forms : undefined;
}

function guardObject(
  published: Record<string, unknown>,
  publishedOriginal: unknown,
  appOriginal: unknown,
  options: GuardOptions): Record<string, unknown> | undefined
{
  let result: Record<string, unknown> = {};
  let po = isObject(publishedOriginal) ? publishedOriginal : undefined;
  let ao = isObject(appOriginal) ? appOriginal : undefined;

  for (let key of Object.keys(published))
  {
    let value = published[key];
    let poValue = po ? po[key] : undefined;
    let aoValue = ao ? ao[key] : undefined;

    if (isContainer(value))
    {
      let guarded = guardObject(value, poValue, aoValue, options);

      if (guarded)
        result[key] = guarded;

      continue;
    }

    let match = options.pluralKeys ? PLURAL_KEY.exec(key) : null;
    let same = match ?
      sameOriginal(getPluralForms(po, match[1]), getPluralForms(ao, match[1])) :
      sameOriginal(poValue, aoValue);

    if (same)
      result[key] = value;
  }

  return (Object.keys(result).length > 0) ? result : undefined;
}

// The published translations whose original text is the same in the published original and in
// the original that the application was built with: the translations of this version of the
// application. A translation of a text that has changed, or of a key that the application doesn't
// have, is left out, so the application's own translation is used for it. The messages are nested
// objects, as in a JSON resource file; a message is a string or a message descriptor
// ({ defaultMessage }). Without a published original (null), there is nothing to compare with, and
// the published translations are returned as they are.
export function guardMessages<T extends Record<string, unknown>>(
  published: T,
  publishedOriginal: Record<string, unknown> | null | undefined,
  appOriginal: Record<string, unknown> | null | undefined,
  options?: GuardOptions | null): T
{
  if (!publishedOriginal || !appOriginal || !isObject(published))
    return published;

  return (guardObject(published, publishedOriginal, appOriginal, options || {}) || {}) as T;
}

// The text of a file as JSON, or null if it isn't JSON
export function parseJson(text: string | null | undefined): Record<string, unknown> | null
{
  if (!text)
    return null;

  try
  {
    let value = JSON.parse(text);
    return isObject(value) ? value : null;
  }
  catch
  {
    return null;
  }
}

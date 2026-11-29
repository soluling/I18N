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

// A downloaded or saved file: its language and its text
export interface OtaFile
{
  id: string;
  data: string;
}

// A file saved in the browser
interface CachedFile
{
  hash: string;
  data: string;
  format: string;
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
function getPublishedLanguages(items: ManifestItem[], options: OtaOptions): string[]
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

// For the tests: forget the manifests read on this page load
export function resetOta()
{
  manifestRequests = {};
}

// Reads the project's manifest: the static one on the CDN first - it costs nothing on Soluling's
// servers however many visitors the application has - and the API's when the CDN doesn't have one
// yet. Saves the published languages in the browser. Resolves to null on failure.
export function readManifest(projectGuid: string, options: OtaOptions | null, timeout: number): Promise<ManifestItem[] | null>
{
  options = options || {};

  let key = projectGuid.toLowerCase();

  if (key in manifestRequests)
    return manifestRequests[key];

  let apiUrl = (options.apiUrl || SOLULING_API_URL).replace(/\/+$/, '');
  let cdnUrl = ((options.cdnUrl !== undefined) ? options.cdnUrl : SOLULING_CDN_URL)?.replace(/\/+$/, '');
  let manifest = cdnUrl ? fetchText(`${cdnUrl}/${projectGuid}/manifest.json`, timeout) : Promise.resolve<string | null>(null);
  let cache = options.cache !== false;
  let languageOptions = options;

  let request = manifest.then(text => text || fetchText(`${apiUrl}/artifacts/${projectGuid}/manifest`, timeout)).then(text =>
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
      writeCachedLanguages(projectGuid, getPublishedLanguages(items, languageOptions));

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

  return readManifest(projectGuid, options, timeout).then(items =>
  {
    if (!items)
      return null;

    for (let id of candidates)
    {
      let item = items.find(i => i.language && (i.language.toLowerCase() === id.toLowerCase()) && filter(i.fileName));

      if (!item)
        continue;

      let cached = cache ? readCache(projectGuid, id, options.cacheName) : null;

      if (cached && (cached.hash === item.hash) && (cached.format === format))
      {
        saveChecked(projectGuid);
        return { id, data: cached.data };
      }

      let found = item;

      return fetchText(found.url, timeout).then(data =>
      {
        // A failed download is checked again on the next load
        if (!data)
          return null;

        if (cache)
          writeCache(projectGuid, id, options.cacheName, { hash: found.hash, data, format });

        saveChecked(projectGuid);
        return { id, data };
      });
    }

    // Nothing of the candidate languages published: checked all the same
    saveChecked(projectGuid);
    return null;
  });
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
  let timeout = (opts.timeout != null) ? opts.timeout : 3000;

  // Check now: read the manifest again and download a newer file, or use the saved one
  if (opts.refresh)
  {
    delete manifestRequests[projectGuid.toLowerCase()];

    return downloadFile(projectGuid, candidates, opts, timeout).catch(() => null).then(file =>
      file || loadOtaFile(projectGuid, candidates, { ...opts, refresh: false, checkInterval: DEFAULT_CHECK_INTERVAL }));
  }

  // Saved before: use it now, and check for a newer one for the next load
  if (opts.cache !== false)
  {
    for (let id of candidates)
    {
      let cached = readCache(projectGuid, id, opts.cacheName);

      if (cached && (cached.format === format))
      {
        let interval = (opts.checkInterval != null) ? opts.checkInterval : DEFAULT_CHECK_INTERVAL;

        if (!checkedRecently(projectGuid, interval))
          downloadFile(projectGuid, candidates, opts, 0).catch(() => null);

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
  let timeout = (opts.timeout != null) ? opts.timeout : 3000;
  let interval = (opts.checkInterval != null) ? opts.checkInterval : DEFAULT_CHECK_INTERVAL;
  let cached = (opts.cache !== false) ? readCachedLanguages(projectGuid) : null;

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

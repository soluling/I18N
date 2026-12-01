import { Injectable } from '@angular/core';
import { MessageId, TargetMessage } from '@angular/localize';
import
{
  getCandidateIds,
  getCookie,
  getOtaLanguages as getPublishedLanguages,
  loadOtaFile,
  OtaChannel,
  OtaOptions as CoreOtaOptions,
  setCookie,
  SOLULING_API_URL,
  SOLULING_CDN_URL
} from '@soluling/ota';

// The cookie functions and the default addresses of Soluling Cloud come from @soluling/ota, the
// over-the-air core shared with the other JavaScript localization libraries
export { getCookie, setCookie, SOLULING_API_URL, SOLULING_CDN_URL };

// A type that contains the translations
export type Translations = Record<MessageId, TargetMessage>;

// Stores the locale id of the loaded resource
let resourceLocale: string = 'en-US';

// The format of the resource files
// - json: Angular JSON, { "locale": "fi", "translations": { "id": "text" } }
// - arb: Application Resource Bundle, { "@@locale": "fi", "id": "text", "@id": { "description": "..." } }.
//   Unlike Angular JSON, the extracted file contains the descriptions, so translators see them.
export type ResourceFormat = 'json' | 'arb';

// Convert resource file data to Translations
function parseTranslations(fileData: string, format: ResourceFormat = 'json'): Translations
{
  if (!fileData)
    return null;

  let data = JSON.parse(fileData);

  if (format === 'arb')
  {
    // Every key that does not start with @ is a message. @@locale is the locale and @id the
    // metadata (description, locations) of message id.
    let translations: Translations = {};

    for (let key of Object.keys(data))
    {
      if (!key.startsWith('@') && (typeof data[key] === 'string'))
        translations[key] = data[key];
    }

    return translations;
  }

  // Converts JSON file into JavaScript object and cast that to the type of the strongly typed translation
  let translations: Translations = data.translations;
  return translations;
}

// Get a resource file URL
function getLanguageUrl(baseUrl: string, id: string, format: ResourceFormat = 'json'): string
{
  return `${baseUrl}/${id}.${format}`;
}

// Load resources from the specific URL
export function getTranslationsByUrl(
  url: string,
  id: string,
  setLocaleId: boolean = true,
  format: ResourceFormat = 'json'): Promise<Translations>
{
  return fetch(url)
    .then(response =>
    {
      if (!response.ok)
        return null;

      return response.text();
    })
    .then((data: string) =>
    {
      if (data && setLocaleId)
        resourceLocale = id;

      return parseTranslations(data, format);
    })
    .catch(() => null);
}

// Load resources matching the give language id. If not found, use the fallback ids.
export function getTranslationsById(
  baseUrl: string,
  id: string,
  fallbacks: string[],
  setLocaleId: boolean,
  format: ResourceFormat = 'json'): Promise<Translations>
{
  return getTranslationsByUrl(getLanguageUrl(baseUrl, id, format), id, setLocaleId, format).then(translations =>
    {
      // If translations were found return it
      if (translations)
        return translations;

      // No translations were found. Try the parent language, if any.
      let parts = id.split('-');

      if (parts.length > 1)
      {
        // Try the parent id. For example de-DE -> de
        let parentId = parts[0];

        for (let i = 1; i < parts.length - 1; i++)
          parentId = parentId + '-' + parts[i];

        return getTranslationsById(baseUrl, parentId, fallbacks, setLocaleId, format);
      }
      else
      {
        // No more parents. Try the first language in the fallback list, if any.
        if (fallbacks.length > 0)
        {
          let id = fallbacks.shift();
          return getTranslationsById(baseUrl, id, fallbacks, setLocaleId, format);
        }
        else
        {
          // No more fallback languages. Return null (e.g., no translations found)
          return null;
        }
      }
    });
}

export interface TranslateOptions
{
  ingoreCountry?: boolean;    // Ignore the country part in the locale if. Default false
  tryAllLanguages?: boolean;  // Try all languages in Accept-Language. Default true
  setLocaleId?: boolean;      // Set LOCALE_ID to match the loaded resource. Default true
  fallbackId?: string;        // Specifies the fallback language/locale id. Default en
  locale?: string;            // Specifies the locale to be loaded. Separate multiple locales with a semicolon (;). If null or empty use the browser language. Default null
  cookieName?: string;        // Specifies the cookie name that stores the language. If null cookies are ignored. Default null
  format?: ResourceFormat;    // Specifies the format of the resource files: json (<id>.json) or arb (<id>.arb). Default json
}

// Load resources matching the browser language(s)
export function getTranslationsEx(
  baseUrl: string,
  options: TranslateOptions = null): Promise<Translations>
{
  let ingoreCountry = false;
  let tryAllLanguages = true;
  let setLocaleId = true;
  let fallbackId = "en";
  let locale: string = null;
  let cookieName = null;
  let format: ResourceFormat = 'json';

  if (options)
  {
    if (options.format)
      format = options.format;

    if (options.ingoreCountry != null)
      ingoreCountry = options.ingoreCountry;

    if (options.tryAllLanguages != null)
      tryAllLanguages = options.tryAllLanguages;

    if (options.setLocaleId != null)
      setLocaleId = options.setLocaleId;

    if (options.fallbackId)
      fallbackId = options.fallbackId;

    if (options.locale)
      locale = options.locale;

    if (options.cookieName)
      cookieName = options.cookieName;
  }

  if (cookieName)
    locale = getCookie(cookieName);

  // Get a copy of the browser languages
  let languages = [];

  if (locale)
    languages = locale.split(';');
  else if (!ingoreCountry)
    languages = [...navigator.languages];
  else
  {
    for (let language of navigator.languages)
    {
      let parts = language.split('-');
      let id = parts[0];

      if (languages.indexOf(id) == -1)
        languages.push(id);
    }
  }

  // Take the first id from the language list
  let id = languages.shift();

  // If only first should be tried clear the language list
  if (!tryAllLanguages)
    languages = [];

  // If a fallback has been specified and the language list does not contain it, add the fallback to the list
  if (fallbackId && (fallbackId !== id) && (languages.indexOf(fallbackId) == -1))
    languages.push(fallbackId);

  // Get the translations
  return getTranslationsById(baseUrl, id, languages, setLocaleId, format);
}

// Load resources matching the browser language(s)
export function getTranslations(
  baseUrl: string,
  ingoreCountry: boolean = false,
  tryAllLanguages: boolean = true,
  setLocaleId: boolean = true,
  fallbackId: string = 'en',
  locale: string = null,
  cookieName: string = null,
  format: ResourceFormat = 'json'): Promise<Translations>
{
  let options: TranslateOptions =
  {
    ingoreCountry,
    tryAllLanguages,
    setLocaleId,
    fallbackId,
    locale,
    cookieName,
    format
  };

  return getTranslationsEx(baseUrl, options);
}

// Over-the-air (OTA) translation updates from Soluling Cloud.
//
// The translations come from the files published in Soluling Cloud (Publish artifacts on the
// project's Manage page), so a translation fix or a new language reaches the users without a new
// build of the application. The application starts as fast as before: after the first visit it uses
// the translations saved in the browser, and checks for newer ones in the background - a newer file
// is used on the next load. On the first visit it downloads them, and if that fails or takes too
// long, it uses the files of the application (fallbackUrl), as getTranslationsEx does.
//
// Message ids are made from the original texts, so a published file with texts the application
// doesn't have is harmless, and a text it lacks shows in the original language. Every version of
// the application can use the same published files.
//
// The manifest, the browser cache, and the checks are in @soluling/ota; this file parses the files
// into Angular's translations.

export interface OtaOptions extends TranslateOptions
{
  apiUrl?: string;                            // Soluling's API, for the manifest when the CDN doesn't have it. Default https://www.soluling.com/api
  cdnUrl?: string;                            // The published files on Soluling's CDN, where the manifest is read first. Default https://www.soluling.com/artifacts
  fallbackUrl?: string;                       // The application's own files, as in getTranslationsEx, when nothing is downloaded yet. Null for none. Default assets/i18n
  timeout?: number;                           // Milliseconds to wait for the first download before using fallbackUrl. Default 3000
  fileFilter?: (fileName: string) => boolean; // Which published files are the application's, when the project has others too. Default: the files of the format (.json or .arb)
  cache?: boolean;                            // Save the translations in the browser (localStorage). Default true
  checkInterval?: number;                     // Milliseconds between the background checks for newer translations. Default a day; 0 checks on every load
  channel?: OtaChannel | null;                // 'staging': the project's staging channel for in-context editing, with the hidden ids - the in-context editor's Update page. Only in a staging build. Default null
}

// The options of @soluling/ota: the files of the format, unless fileFilter chooses them
function getCoreOptions(options: OtaOptions): CoreOtaOptions
{
  let format: ResourceFormat = options.format || 'json';

  return {
    ...options,
    format,
    fileFilter: options.fileFilter || ((fileName: string) => fileName.toLowerCase().endsWith('.' + format))
  };
}

// Load the translations of the project published in Soluling Cloud - see the comment above
export function getOtaTranslations(
  projectGuid: string,
  options: OtaOptions = null): Promise<Translations>
{
  options = options || {};

  let format: ResourceFormat = options.format || 'json';
  let setLocaleId = options.setLocaleId !== false;
  let fallbackUrl = (options.fallbackUrl !== undefined) ? options.fallbackUrl : 'assets/i18n';

  return loadOtaFile(projectGuid, getCandidateIds(options), getCoreOptions(options)).then(file =>
  {
    if (file)
    {
      let translations = parseTranslations(file.data, format);

      if (translations && setLocaleId)
        resourceLocale = file.id;

      return translations;
    }

    // Nothing published or downloaded: the application's own files
    if (fallbackUrl)
      return getTranslationsEx(fallbackUrl, options);

    return null;
  });
}

// The languages published in Soluling Cloud for the project, such as ['de', 'fi', 'ja'] - for a
// language list that also has the languages added after the release. Only the languages of the
// application's files (format or fileFilter) are included, and not the original language, which has
// no published file. After the first read the list comes from the browser at once, and is read
// again in the background once a checkInterval, so a newly published language is in the list on
// the next load. Resolves to an empty list if nothing is published or the read fails. Uses the same
// manifest as getOtaTranslations, read only once per page load.
export function getOtaLanguages(
  projectGuid: string,
  options: OtaOptions = null): Promise<string[]>
{
  return getPublishedLanguages(projectGuid, getCoreOptions(options || {}));
}

// The language of the loaded translations, such as fi or zh-Hant, or en-US when none were loaded -
// the same as LocaleService.localeId, without dependency injection
export function getLoadedLocale(): string
{
  return resourceLocale;
}

// Service that provides you the active resource locale
@Injectable()
export class LocaleService
{
  get localeId(): string
  {
    return resourceLocale;
  }
}

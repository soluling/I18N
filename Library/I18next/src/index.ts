// An i18next backend that loads the translations published in Soluling Cloud, over the air, and
// the application's own files when nothing is published or downloaded yet:
//
//   import i18next from 'i18next';
//   import { SolulingOtaBackend } from '@soluling/i18next';
//
//   i18next.use(SolulingOtaBackend).init({
//     backend: { projectGuid: '<project GUID>', loadPath: '/locales/{{lng}}.json' },
//     ...
//   });
//
// It doesn't import i18next, so it works with any version that has backends (21 and later), and
// with react-i18next, next-i18next, i18next-vue, and angular-i18next. The manifest, the browser
// cache, and the checks are in @soluling/ota, the over-the-air core of Soluling's JavaScript
// libraries.

import { guardMessages, loadOtaFile, OtaOptions, parseJson, withParents } from '@soluling/ota';

// The published languages, for the application's language list, so that an application needs only
// this package
export { getOtaLanguages, SOLULING_API_URL, SOLULING_CDN_URL } from '@soluling/ota';
export type { OtaOptions } from '@soluling/ota';

export interface SolulingOtaBackendOptions extends OtaOptions
{
  // The GUID of the Soluling Cloud project, from its Manage page. Empty: only the application's own files are used.
  projectGuid?: string;

  // The application's own files, as in i18next-http-backend: {{lng}} is the language and {{ns}} the namespace. Null for none. Default /locales/{{lng}}/{{ns}}.json
  loadPath?: string | null;

  // Which published files are the namespace's. Default: a .json file named by the namespace
  // (fi/translation.json), or, for the default namespace, a .json file named by its language (fi.json)
  namespaceFilter?: (fileName: string, namespace: string) => boolean;

  // Use a published translation only when its original text is the same as in this version of the
  // application, so that a text changed in a later version but kept in the same key doesn't get
  // the translation of the new text. The original texts of the application come from its own file of
  // originalLanguage (loadPath). Default true
  guard?: boolean;

  // The language of the application's original texts. Default i18next's fallbackLng, or en
  originalLanguage?: string;
}

function isObject(value: unknown): value is Record<string, unknown>
{
  return !!value && (typeof value === 'object') && !Array.isArray(value);
}

// The messages of over merged over those of base: a namespace of both is merged, so that a key that
// over doesn't have keeps base's message
function mergeMessages(base: Record<string, unknown> | null, over: Record<string, unknown>): Record<string, unknown>
{
  let result: Record<string, unknown> = { ...(base || {}) };

  for (let [key, value] of Object.entries(over))
  {
    let current = result[key];
    result[key] = (isObject(current) && isObject(value)) ? mergeMessages(current, value) : value;
  }

  return result;
}

// The first language of i18next's fallbackLng: 'en', ['en'], or { default: ['en'] }
function getFallbackLanguage(value: unknown): string | undefined
{
  if (typeof value === 'string')
    return value;

  if (Array.isArray(value))
    return (typeof value[0] === 'string') ? value[0] : undefined;

  if (isObject(value))
    return getFallbackLanguage(value.default);

  return undefined;
}

// The callback of i18next's read
type ReadCallback = (error: unknown, data: Record<string, unknown> | null | boolean) => void;

// fi.json, fi-FI.json, zh-Hant.json: a file named by its language
const LANGUAGE_FILE = /^[a-z]{2,3}([-_][a-z0-9]{2,8})*\.json$/i;

function getBaseName(fileName: string): string
{
  let parts = fileName.split(/[\\/]/);
  return parts[parts.length - 1];
}

function defaultNamespaceFilter(defaultNamespace: string): (fileName: string, namespace: string) => boolean
{
  return (fileName, namespace) =>
  {
    let baseName = getBaseName(fileName);

    if (baseName.toLowerCase() === `${namespace.toLowerCase()}.json`)
      return true;

    return (namespace === defaultNamespace) && LANGUAGE_FILE.test(baseName);
  };
}

function interpolate(path: string, language: string, namespace: string): string
{
  return path.replace(/\{\{\s*lng\s*\}\}/g, language).replace(/\{\{\s*ns\s*\}\}/g, namespace);
}

export class SolulingOtaBackend
{
  static type = 'backend';
  type = 'backend';

  private options: SolulingOtaBackendOptions = {};
  private defaultNamespace = 'translation';
  private originalLanguage = 'en';

  // The application's own original file of each namespace, read once
  private originals: Record<string, Promise<Record<string, unknown> | null>> = {};

  // Set by updateOtaTranslations: the reads download the newest files now
  refresh = false;

  constructor(services?: unknown, backendOptions?: SolulingOtaBackendOptions, i18nextOptions?: Record<string, unknown>)
  {
    if (backendOptions)
      this.init(services, backendOptions, i18nextOptions);
  }

  init(_services: unknown, backendOptions?: SolulingOtaBackendOptions, i18nextOptions?: Record<string, unknown>)
  {
    this.options = { ...(backendOptions || {}) };

    let defaultNamespace = i18nextOptions?.defaultNS;

    if (Array.isArray(defaultNamespace))
      defaultNamespace = defaultNamespace[0];

    if (typeof defaultNamespace === 'string')
      this.defaultNamespace = defaultNamespace;

    this.originalLanguage = this.options.originalLanguage || getFallbackLanguage(i18nextOptions?.fallbackLng) || 'en';
    this.originals = {};
  }

  // Whether the published translations are compared with the application's original texts: that
  // needs the application's own files
  private get guarding(): boolean
  {
    let loadPath = (this.options.loadPath !== undefined) ? this.options.loadPath : '/locales/{{lng}}/{{ns}}.json';
    return (this.options.guard !== false) && !!loadPath;
  }

  private loadOriginal(namespace: string): Promise<Record<string, unknown> | null>
  {
    if (!(namespace in this.originals))
      this.originals[namespace] = this.loadOwn(this.originalLanguage, namespace);

    return this.originals[namespace];
  }

  read(language: string, namespace: string, callback: ReadCallback)
  {
    this.load(language, namespace).then(
      data => callback(null, data),
      error => callback(error, false));
  }

  private async load(language: string, namespace: string): Promise<Record<string, unknown> | null>
  {
    let options = this.options;
    let guid = (options.projectGuid || '').trim();

    // cimode shows the keys, and dev is i18next's development language: neither is published
    if (guid && (language !== 'cimode') && (language !== 'dev'))
    {
      let filter = options.namespaceFilter || defaultNamespaceFilter(this.defaultNamespace);

      // i18next asks for each language of its fallback chain itself, so only this language is
      // tried here, and the parent (de for de-DE) when the language has no file of its own
      let guarding = this.guarding;

      let file = await loadOtaFile(guid, withParents([language]), {
        ...options,
        refresh: this.refresh || options.refresh,
        cacheName: namespace,
        originals: guarding,
        fileFilter: fileName => fileName.toLowerCase().endsWith('.json') && filter(fileName, namespace),
      });

      // An invalid file: use the application's own one
      let published = file ? parseJson(file.data) : null;

      if (published)
      {
        let publishedOriginal = guarding ? parseJson(file!.original) : null;
        let appOriginal = publishedOriginal ? await this.loadOriginal(namespace) : null;

        if (!publishedOriginal || !appOriginal)
          return published;

        // The translations of this version's texts, over the application's own translations, which
        // it has for the texts whose published translation is left out
        let guarded = guardMessages(published, publishedOriginal, appOriginal, { pluralKeys: true });
        return mergeMessages(await this.loadOwn(language, namespace), guarded);
      }
    }

    return this.loadOwn(language, namespace);
  }

  // The application's own file of the language, or null if it has none (such as the original language)
  private async loadOwn(language: string, namespace: string): Promise<Record<string, unknown> | null>
  {
    let loadPath = (this.options.loadPath !== undefined) ? this.options.loadPath : '/locales/{{lng}}/{{ns}}.json';

    if (!loadPath)
      return null;

    try
    {
      let response = await fetch(interpolate(loadPath, language, namespace));

      if (!response.ok)
        return null;

      return await response.json();
    }
    catch
    {
      return null;
    }
  }
}

// The part of an i18next instance that updateOtaTranslations uses
interface I18nInstance
{
  services?: { backendConnector?: { backend?: unknown } };
  reloadResources(languages?: string | string[], namespaces?: string | string[]): Promise<void>;
}

// Checks Soluling Cloud for newer translations now, and reloads the loaded languages and namespaces
// with them, such as for a "Check for new translations" command. Without it, newer translations are
// downloaded in the background once a checkInterval and used on the next load. Resolves to false if
// the instance doesn't use SolulingOtaBackend. With react-i18next, set react.bindI18n to
// 'languageChanged loaded' so that the components show the reloaded translations.
export async function updateOtaTranslations(i18n: I18nInstance): Promise<boolean>
{
  let backend = i18n.services?.backendConnector?.backend;

  if (!(backend instanceof SolulingOtaBackend))
    return false;

  backend.refresh = true;

  try
  {
    await i18n.reloadResources();
  }
  finally
  {
    backend.refresh = false;
  }

  return true;
}

export default SolulingOtaBackend;

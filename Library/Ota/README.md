# @soluling/ota

The over-the-air core of Soluling's JavaScript libraries. It reads the files published in [Soluling Cloud](https://www.soluling.com/Documentation/OTA), saves them in the browser, and checks for newer ones, so that a translation fix or a new language reaches the users without a new build or deployment.

You don't usually install it yourself: the package of your localization library uses it, and npm installs it with that package.

| Localization library | Package |
| --- | --- |
| Angular's own localization (`$localize`) | [@soluling/angular](https://www.npmjs.com/package/@soluling/angular) |
| i18next (React, Next.js, Vue, Angular) | [@soluling/i18next](https://www.npmjs.com/package/@soluling/i18next) |
| React Intl (react-intl, FormatJS) | [@soluling/react-intl](https://www.npmjs.com/package/@soluling/react-intl) |
| Vue I18n (Vue 3) | [@soluling/vue-i18n](https://www.npmjs.com/package/@soluling/vue-i18n) |
| next-intl (Next.js) | [@soluling/next-intl](https://www.npmjs.com/package/@soluling/next-intl) |

## For other localization libraries

`loadOtaFile` returns the published file of the first language that has one, as text, and the application gives it to its localization library:

```js
import { getCandidateIds, loadOtaFile } from '@soluling/ota';

const file = await loadOtaFile('<project GUID>', getCandidateIds(), { fileFilter: fileName => fileName.endsWith('.json') });

if (file)
  library.addMessages(file.id, JSON.parse(file.data));    // file.id is the language, such as fi
else
  ...                                                     // the application's own files
```

After the first visit, `loadOtaFile` returns the file saved in the browser at once, and checks for a newer one in the background once a day (`checkInterval`); a newer file is used on the next load. On the first visit it downloads the file, and resolves to null when nothing is published, or the download fails or takes longer than `timeout`. Set `refresh` to download now, such as for a *Check for new translations* command.

`getCandidateIds` lists the browser's languages, each with its parents (`de-CH`, `de`), and the fallback language. Use `withParents(['de-CH'])` for a language that the application chooses. `getOtaLanguages` resolves to the published languages, such as `['de', 'fi', 'ja']`, for the application's language list.

| Option | Default | |
| --- | --- | --- |
| `fileFilter` | all the files | Which published files to use: `(fileName) => boolean` |
| `timeout` | `3000` | Milliseconds to wait for the first download |
| `checkInterval` | a day | Milliseconds between the background checks for newer files; 0 checks on every load |
| `refresh` | `false` | Download now, and use the saved file only if the download fails |
| `cache` | `true` | Save the files in the browser (localStorage) |
| `cacheName` | none | Separates the files that one application saves, such as the namespaces of i18next |
| `format` | `json` | The format of the files; a saved file of another format is not used |
| `cdnUrl` | `https://www.soluling.com/artifacts` | The published files on Soluling's CDN, where the manifest is read first |
| `apiUrl` | `https://www.soluling.com/api` | Soluling's API, for the manifest when the CDN doesn't have it |
| `originals` | `false` | Also load the original file that the published file was built from, as `file.original`. See below. |
| `channel` | none | `'staging'` reads the project's staging channel for in-context editing. See below. |

## The staging channel of in-context editing

A staging deployment of the application, where reviewers translate on the page with Soluling's [in-context editing](https://www.soluling.com/Documentation/InContextWeb), can read the project's staging channel instead of the published files. When a reviewer clicks **Update page** in the in-context editor, Soluling Cloud builds the files with the hidden ids of in-context editing and publishes them to the staging channel. The page then reloads, and the application shows the new translations itself, including the ones the editor can't show on the page, such as plurals and texts with placeholders.

```js
const file = await loadOtaFile('<project GUID>', ['fi'], { channel: environment.staging ? 'staging' : undefined });
```

With `channel: 'staging'`:

- The manifest is read from the API only (`artifacts/{projectGuid}/staging/manifest`), never from the CDN, so a new build is seen at once.
- Every load waits for the manifest and uses the newest files. The published files are used at once and checked in the background instead.
- The files are saved in the browser under their own keys, apart from the published ones.
- The page gets `window.solulingStaging` and a `soluling-staging` event, which show the in-context editor's **Update page** button.

The project's staging channel must be on (Manage Project, *Staging channel*). The API serves the staging manifest only to the project's in-context editing sites and `localhost`. Never use the staging channel in production.

## Several versions of the application

Soluling Cloud has one translation for each key, made for the text that the project has now. When the developers change the text of a key but keep the key, such as *Save* to *Save and close*, a version of the application built before the change still has *Save*, but the published translation is for *Save and close*.

With the `originals` option, `loadOtaFile` also returns the original file that the published file was built from, such as `en.json`. `guardMessages` compares its texts with the original that the application was built with, and keeps only the translations whose original text is the same, the translations of this version of the application:

```js
import { loadOtaFile, guardMessages, parseJson } from '@soluling/ota';
import en from './locales/en.json';    // the application's own original

const file = await loadOtaFile('<project GUID>', ['fi'], { originals: true });

if (file)
{
  const messages = guardMessages(JSON.parse(file.data), parseJson(file.original), en);
  library.addMessages(file.id, messages);    // over the application's own translations
}
```

A translation of a changed text, or of a key that the application doesn't have, is left out, so the application's own translation shows for it. Every other translation, such as a fix made in Soluling Cloud, reaches all the versions. The messages are nested objects; a message is a string, or a message descriptor such as React Intl's `{ defaultMessage }`. With `{ pluralKeys: true }`, i18next's plural keys (`hours_one`, `hours_few`) are compared with all the original forms of their plural.

Soluling Cloud publishes the originals of the i18next, React Intl, Vue I18n, and next-intl files in `originals.json` next to the manifest, when it builds the project. Until it does, such as before the project is built again, `file.original` is null and `guardMessages` returns the translations as they are.

## Versions

| Version | |
| --- | --- |
| 1.4 | The `channel: 'staging'` option: the staging channel of in-context editing, for the in-context editor's Update page. |
| 1.3 | The `originals` option and `guardMessages`: a translation of a text that has changed since this version of the application is not used. |
| 1.2 | `readManifest` reads the manifest again with `refresh`, for servers, where a process lives longer than a page; `getPublishedLanguages`. |
| 1.1 | The i18next backend moved to its own package, [@soluling/i18next](https://www.npmjs.com/package/@soluling/i18next). |
| 1.0 | The first version, with the i18next backend as `@soluling/ota/i18next`. |

## Build and test

```
npm install
npm test
```

The tests run a stand-in for Soluling's CDN and API, so they need no network.

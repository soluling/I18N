# @soluling/i18next

Over-the-air translations from [Soluling Cloud](https://www.soluling.com/Documentation/OTA) for [i18next](https://www.i18next.com): when you translate in Soluling Cloud and publish the project's files, a translation fix or a new language reaches your users without a new build or deployment. Works with React (react-i18next), Next.js (next-i18next), Vue (i18next-vue), Angular (angular-i18next), and plain JavaScript.

```
npm install @soluling/i18next
```

```js
import i18next from 'i18next';
import { initReactI18next } from 'react-i18next';
import { SolulingOtaBackend } from '@soluling/i18next';

i18next
  .use(SolulingOtaBackend)
  .use(initReactI18next)
  .init({
    fallbackLng: 'en',
    backend: {
      projectGuid: '<project GUID>',          // from the Overview tab of the project's Manage page
      loadPath: '/locales/{{lng}}.json',       // the application's own files
    },
    react: { bindI18n: 'languageChanged loaded' },
  });
```

`SolulingOtaBackend` loads the published file of the language and the namespace. After the first visit, it uses the one saved in the browser at once, and checks for a newer one in the background once a day; a newer file is used on the next load. When nothing is published, the first download fails, or it takes longer than `timeout`, it loads the application's own file from `loadPath`, as i18next-http-backend does. Without a `projectGuid`, it loads only the application's own files.

It doesn't import i18next, so it works with the i18next of the application, version 21 or later.

Make the Soluling Cloud project from the original file, such as `public/locales/en.json`, with *i18next resource file* as the source type, and turn on *Publish artifacts* on the *Integrations* tab of the project's Manage page. The published file of a namespace is a `.json` file named by the namespace (`fi/translation.json`), or, for the default namespace, a file named by its language (`fi.json`). Set `namespaceFilter` for other names.

## Check for new translations

To check for newer translations now and show them at once, such as for a *Check for new translations* command:

```js
import { updateOtaTranslations } from '@soluling/i18next';

await updateOtaTranslations(i18next);
```

With react-i18next, set `react.bindI18n` to `'languageChanged loaded'`, so that the components render the reloaded translations.

## Languages added later

A language that you add in Soluling Cloud reaches the users too. `getOtaLanguages` resolves to the published languages, such as `['de', 'fi', 'ja']`, so that the application's language list shows them:

```js
import { getOtaLanguages } from '@soluling/i18next';

const published = await getOtaLanguages('<project GUID>', { fileFilter: fileName => fileName.endsWith('.json') });
```

After the first read, the list comes from the browser at once and is read again in the background once a day. Don't limit i18next to the built-in languages with `supportedLngs`, or it won't load a language added later.

## Several versions of the application

When the developers change the text of a key but keep the key, such as *Save* to *Save and close*, Soluling Cloud's translation is for the new text, and a version of the application built before the change still has *Save*. The backend compares the original texts: it uses a published translation only when its original text is the same as in the application's own file of the original language (`originalLanguage`, by default i18next's `fallbackLng`), and the application's own translation for the others. A fix made in Soluling Cloud reaches all the versions whose text it is. Plurals (`hours_one`, `hours_few`) are compared with all their original forms.

It needs nothing from you: the backend reads the original file with `loadPath`, and Soluling Cloud publishes the originals when it builds the project. Until then the published translations are used as they are. Set `guard: false` to use them always.
## Options

| Option | Default | |
| --- | --- | --- |
| `projectGuid` | none | The GUID of the Soluling Cloud project. Empty: only the application's own files |
| `loadPath` | `/locales/{{lng}}/{{ns}}.json` | The application's own files. Null for none |
| `namespaceFilter` | the namespace's file | Which published files are the namespace's: `(fileName, namespace) => boolean` |
| `timeout` | `3000` | Milliseconds to wait for the first download |
| `guard` | `true` | Use a published translation only when its original text is the same as in this version of the application |
| `originalLanguage` | i18next's `fallbackLng` | The language of the application's original texts |
| `checkInterval` | a day | Milliseconds between the background checks for newer files; 0 checks on every load |
| `cache` | `true` | Save the files in the browser (localStorage) |
| `cdnUrl` | `https://www.soluling.com/artifacts` | The published files on Soluling's CDN, where the manifest is read first |
| `apiUrl` | `https://www.soluling.com/api` | Soluling's API, for the manifest when the CDN doesn't have it |
| `channel` | none | `'staging'`: read the project's staging channel for in-context editing, the files of the in-context editor's **Update page**, instead of the published files. Only in a staging build. See [@soluling/ota](https://www.npmjs.com/package/@soluling/ota#the-staging-channel-of-in-context-editing) |

The manifest, the browser cache, and the checks are in [@soluling/ota](https://www.npmjs.com/package/@soluling/ota), the over-the-air core of Soluling's JavaScript libraries, which npm installs with this package.

See the [React i18next OTA sample](https://github.com/soluling/I18N/tree/master/Samples/React/Driving/i18next-ota).

## Build and test

```
npm install
npm test
```

The tests run a stand-in for Soluling's CDN and API, so they need no network, and run i18next with the backend.

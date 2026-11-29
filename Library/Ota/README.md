# @soluling/ota

The over-the-air core of Soluling's JavaScript libraries. It reads the files published in [Soluling Cloud](https://www.soluling.com/Documentation/OTA), saves them in the browser, and checks for newer ones, so that a translation fix or a new language reaches the users without a new build or deployment.

You don't usually install it yourself: the package of your localization library uses it, and npm installs it with that package.

| Localization library | Package |
| --- | --- |
| i18next (React, Next.js, Vue, Angular) | [@soluling/i18next](https://www.npmjs.com/package/@soluling/i18next) |
| React Intl (react-intl, FormatJS) | [@soluling/react-intl](https://www.npmjs.com/package/@soluling/react-intl) |
| Vue I18n (Vue 3) | [@soluling/vue-i18n](https://www.npmjs.com/package/@soluling/vue-i18n) |
| Angular's own localization (`$localize`) | [@soluling/angular](https://www.npmjs.com/package/@soluling/angular) |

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

## Versions

| Version | |
| --- | --- |
| 1.1 | The i18next backend moved to its own package, [@soluling/i18next](https://www.npmjs.com/package/@soluling/i18next). |
| 1.0 | The first version, with the i18next backend as `@soluling/ota/i18next`. |

## Build and test

```
npm install
npm test
```

The tests run a stand-in for Soluling's CDN and API, so they need no network.

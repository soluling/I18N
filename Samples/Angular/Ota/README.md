# OTA

An Angular application that gets its translations over the air (OTA) from Soluling Cloud with `getOtaTranslations` of [@soluling/angular](https://www.npmjs.com/package/@soluling/angular). When you change a translation in Soluling Cloud and publish the files, the next load of the application shows it, without a new build or deployment. Learn more from [Update the translations over the air](https://www.soluling.com/Guides/Angular#ota) and [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File                    | Description                                                                                  |
| ----------------------- | -------------------------------------------------------------------------------------------- |
| `src/ota.config.ts`     | The GUID of your Soluling Cloud project. Empty: only the application's own files are used.  |
| `src/main.ts`           | Gets the translations before the application starts: over the air, or from the application's own files. |
| `src/locale/messages.xlf` | The extracted original strings with their descriptions, in XLIFF, Angular's default format (`npm run extract`). |
| `src/locale/messages.ntp` | The Soluling project. Its *Format of localized files* is *JSON file*, so *Home \| Build All* writes `fi.json`, `de.json`, and `ja.json` next to `messages.xlf`. |
| `src/locale/fi.json`, ... | The application's own translations, used until the first download, or if it fails. `angular.json` copies them to the `locale` folder of the application. |

The strings are extracted as XLIFF, but the application loads JSON: Angular's runtime translations (`loadTranslations`) are a JSON object of ids and texts, and an XLIFF file can't be loaded at runtime. Soluling builds the JSON from the XLIFF, with the same ids and placeholders as Angular's own JSON format. Soluling also writes the localized XLIFF files, such as `messages.fi.xlf`; the application doesn't use them, and git ignores them.

The runtime files are named by the language only, such as `fi.json`, because the library loads the application's own files from `locale/<language>.json`. The files published in Soluling Cloud can have any name: the application finds them by language.

## Run

```bash
npm install
npm start
```

Without a project GUID, the application works as the Runtime sample: it loads the translations of the browser's language from its own files. Select a language to change it; the language is kept in a cookie.

## Get the translations over the air

1. Sign in to [Soluling Cloud](https://www.soluling.com), add a project on the dashboard, and upload `src/locale/messages.xlf`. Choose *Angular resource file* as the source type, and Finnish, German, and Japanese as the target languages. Translators see the descriptions as comments.
2. Translate the project in Translate.
3. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab, and build the localized files (*Build localized files*). With *Publish artifacts* on, Soluling Cloud builds the runtime JSON files too, and publishes only them: `fi.json` is the file the application loads. The localized XLIFF files can still be downloaded. Copy the project's GUID from the *Overview* tab.
4. Set `SOLULING_PROJECT_GUID` in `src/ota.config.ts`, and run the application. To keep the GUID out of git, copy `src/ota.config.ts` to `src/ota.config.local.ts` (git ignores it), set the GUID there, and run `npm run start:local`.
5. Change a translation in Soluling Cloud, build, and publish again. After a minute, load the page twice: the first load downloads the new translation, and the second shows it. See [How fast a change arrives](#how-fast-a-change-arrives).

The first visit downloads the translations. After that, the application starts with the translations saved in the browser and checks for newer ones in the background, so a newer file is used on the next load. The sample checks on every load (`checkInterval: 0`); leave that out in your application, and it checks once a day.

A language that isn't published yet, and a text that a published file doesn't have, use the application's own files and the original texts.

## How fast a change arrives

After you build and publish in Soluling Cloud, a change can take up to a minute to reach the application: the manifest on the CDN, which lists the published files, can be up to a minute old. A page load that finds a newer file downloads it in the background and keeps showing the translations it started with, as `$localize` translates the texts once, when the application starts. So load the page once to download the change, and once more to see it.

The application runs in each user's browser, so Soluling can't tell it about a new build, the way a webhook tells a server application. Each page load checks for itself - in your application once a day, when you leave `checkInterval` out.

## Add a language over the air

Add the language to the project in Soluling Cloud, translate, build, and publish. A user whose browser prefers that language gets it on the next load, without a new build. The date is formatted with the `localDate` pipe of @soluling/angular (14.5.0 or later), which uses the browser's `Intl` API. The browser has the formats of practically every language, so a new language gets its own date format too, such as *lördag 28 november 2026* in Swedish. Angular's own pipes need Angular's locale data, which is code in the bundle and can't come over the air: `src/app/bootstrap.ts` registers the locale data of the release's languages, and uses the original language as `LOCALE_ID` for a language without it, so the application doesn't fail. The language list on the page has the languages of the application itself and the languages published in Soluling Cloud (`getOtaLanguages`, @soluling/angular 14.4.0 or later), each named in its own language, so a new language is in the list too.

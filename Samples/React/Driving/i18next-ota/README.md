# Driving i18next OTA

The React Driving sample with i18next and over-the-air (OTA) translation updates from Soluling Cloud. For React Intl, see [react-intl-ota](../react-intl-ota). `SolulingOtaBackend` of [@soluling/i18next](https://www.npmjs.com/package/@soluling/i18next) loads the translations published in Soluling Cloud, so a translation fix or a new language reaches the users without a new build, and the application's own files in `public/locales` when nothing is published or downloaded yet. Learn more from [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File | Description |
| ---- | ----------- |
| `src/i18n.js` | i18next with `SolulingOtaBackend`, the browser language detector, and react-i18next. |
| `src/App.jsx` | The application. Its language list has the built-in languages and the languages published in Soluling Cloud (`getOtaLanguages`). *Check for new translations* calls `updateOtaTranslations`. |
| `public/locales/en.json` | The original strings, in i18next's JSON format: plurals are keys with `_one` and `_other`. |
| `public/locales/fi.json`, `de.json`, `ja.json` | The application's own translations. |
| `Ota.ntp` | The Soluling project, made from `en.json`. *Home \| Build All* writes `fi.json` and the others next to it. |
| `.env` | `VITE_SOLULING_PROJECT_GUID`, the GUID of the Soluling Cloud project. Set it in `.env.local`, which git ignores. |

## Run

```
npm install
npm start
```

Open the address that Vite shows. Without a project GUID, the application uses its own files: choose the language from the list.

## Get the translations over the air

1. Create a project in Soluling Cloud from `public/locales/en.json`: on the dashboard, add a project, select the file, and choose *i18next resource file* as the source type. Add Finnish, German, and Japanese. Or upload `Ota.ntp` from Soluling Desktop (*Translate \| Configure Cloud*, *Publish localized artifacts*), or with `SoluMake upload -artifacts Ota.ntp`.
2. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab, translate, and build the localized files. Copy the project's GUID from the *Overview* tab.
3. Create `.env.local` next to `.env`, and start the application again:

   ```
   VITE_SOLULING_PROJECT_GUID=<project-guid>
   ```

4. The application loads the published translations of the language. After the first visit, it uses the ones saved in the browser at once, and checks for newer ones in the background; a newer file is used on the next load.
5. Change a translation in Soluling Cloud, and build again. Click *Check for new translations*: the page shows the new translation at once.

The manifest on Soluling's CDN can be up to a minute old, so a change can take a minute to arrive. The sample checks on every load (`checkInterval: 0`); leave that out in your application, and it checks once a day.

## Languages

A language that you add in Soluling Cloud reaches the users too: add it to the project, translate, and build. The language list shows it, and a user whose browser prefers it gets it, without a new build. i18next is not limited to the built-in languages (`supportedLngs` is not set), so it accepts a published language.

The application's own files are used when nothing is published, so the application works without Soluling Cloud, and when Soluling Cloud can't be reached on the first visit.

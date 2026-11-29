# Driving Vue I18n OTA

The Vue Driving sample with Vue I18n and over-the-air (OTA) translation updates from Soluling Cloud. `installOta` of [@soluling/vue-i18n](https://www.npmjs.com/package/@soluling/vue-i18n) merges the messages published in Soluling Cloud into Vue I18n, over the application's own translations, so a translation fix or a new language reaches the users without a new build. Learn more from [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File | Description |
| ---- | ----------- |
| `src/main.js` | `installOta`, and mounting the application when the messages of the language are loaded. |
| `src/App.vue` | The application. Its language list has the built-in languages and the languages published in Soluling Cloud (`getOtaLanguages`). Changing the language loads its messages first (`ota.load`). *Check for new translations* calls `ota.update`. |
| `src/i18n.js` | Vue I18n with the application's own messages. |
| `src/ota.js` | The project GUID, the options, and the built-in languages. |
| `src/locales/en.json` | The original messages. |
| `src/locales/fi.json`, `de.json`, `ja.json` | The application's own translations. |
| `Ota.ntp` | The Soluling project, made from `en.json`. *Home \| Build All* writes `fi.json` and the others next to it. |
| `.env` | `VITE_SOLULING_PROJECT_GUID`, the GUID of the Soluling Cloud project. Set it in `.env.local`, which git ignores. |

## Run

```
npm install
npm start
```

Open the address that Vite shows. Without a project GUID, the application uses its own translations: choose the language from the list.

## Get the translations over the air

1. Create a project in Soluling Cloud from `src/locales/en.json`: on the dashboard, add a project, select it together with `fi.json`, `de.json`, and `ja.json`, and choose *Vue I18n resource file* as the source type. Soluling Cloud imports the translations of the other files. Or upload `Ota.ntp` from Soluling Desktop (*Translate \| Configure Cloud*, *Publish localized artifacts*), or with `SoluMake upload -artifacts Ota.ntp`.
2. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab, translate, and build the localized files. Copy the project's GUID from the *Overview* tab.
3. Create `.env.local` next to `.env`, and start the application again (Vite reads it only when it starts):

   ```
   VITE_SOLULING_PROJECT_GUID=<project-guid>
   ```

4. The application loads the published messages of the language. After the first visit, it uses the ones saved in the browser at once, and checks for newer ones in the background; a newer file is used on the next load.
5. Change a translation in Soluling Cloud, and build again. Click *Check for new translations*: the page shows the new translation at once.

The manifest on Soluling's CDN can be up to a minute old, so a change can take a minute to arrive. The sample checks on every load (`checkInterval: 0` in `src/ota.js`); leave that out in your application, and it checks once a day.

## Languages

A language that you add in Soluling Cloud reaches the users too: add it to the project, translate, and build. The language list shows it, and its published messages are used, although the application has none of its own for it. A key that the published file doesn't have comes from the application's own messages of the language, and then from English, the fallback language.

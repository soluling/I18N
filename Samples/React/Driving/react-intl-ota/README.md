# Driving React Intl OTA

The React Driving sample with React Intl and over-the-air (OTA) translation updates from Soluling Cloud. `useOtaMessages` of [@soluling/react-intl](https://www.npmjs.com/package/@soluling/react-intl) gives `IntlProvider` the messages published in Soluling Cloud, over the application's own translations, so a translation fix or a new language reaches the users without a new build. For i18next, see [i18next-ota](../i18next-ota). Learn more from [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File | Description |
| ---- | ----------- |
| `src/main.jsx` | `IntlProvider` with the messages of `useOtaMessages`, rendered when they are loaded. |
| `src/App.jsx` | The application. Its language list has the built-in languages and the languages published in Soluling Cloud (`getOtaLanguages`). *Check for new translations* calls the hook's `update`. |
| `src/ota.js` | The project GUID, the options, and the built-in languages. The `original` option, the extracted `en.json`, makes the hook use a published translation only when its English text is the same as in this version of the application. See [Several versions of your app](https://www.soluling.com/Documentation/OTA#versions). |
| `src/translations/en.json` | The messages extracted with `npm run extract`, in FormatJS's format. |
| `src/translations/fi.json`, `de.json`, `ja.json` | The application's own translations. |
| `Ota.ntp` | The Soluling project, made from `en.json`. *Home \| Build All* writes `fi.json` and the others next to it. |
| `.env` | `VITE_SOLULING_PROJECT_GUID`, the GUID of the Soluling Cloud project. Set it in `.env.local`, which git ignores. |

## Run

```
npm install
npm start
```

Open the address that Vite shows. Without a project GUID, the application uses its own translations: choose the language from the list.

## Get the translations over the air

1. Create a project in Soluling Cloud from `src/translations/en.json`: on the dashboard, add a project, select the file, and choose *React-Intl resource file* as the source type. Add Finnish, German, and Japanese. Or upload `Ota.ntp` from Soluling Desktop (*Translate \| Configure Cloud*, *Publish localized artifacts*), or with `SoluMake upload -artifacts Ota.ntp`.
2. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab, translate, and build the localized files. Copy the project's GUID from the *Overview* tab.
3. Create `.env.local` next to `.env`, and start the application again (Vite reads it only when it starts):

   ```
   VITE_SOLULING_PROJECT_GUID=<project-guid>
   ```

4. The application loads the published messages of the language. After the first visit, it uses the ones saved in the browser at once, and checks for newer ones in the background; a newer file is used on the next load.
5. Change a translation in Soluling Cloud, and build again. Click *Check for new translations*: the page shows the new translation at once.

The manifest on Soluling's CDN can be up to a minute old, so a change can take a minute to arrive. The sample checks on every load (`checkInterval: 0` in `src/ota.js`); leave that out in your application, and it checks once a day.

## Languages

A language that you add in Soluling Cloud reaches the users too: add it to the project, translate, and build. The language list shows it, and the published messages are used for it, although the application has no translations of its own for it.

A message that the published file doesn't have comes from the application's own translations, and then from the default message in the code.

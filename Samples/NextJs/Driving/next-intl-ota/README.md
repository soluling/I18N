# Driving next-intl OTA

The Driving sample for Next.js (App Router) with next-intl and over-the-air (OTA) translation updates from Soluling Cloud. `loadOtaMessages` of [@soluling/next-intl](https://www.npmjs.com/package/@soluling/next-intl) gives `getRequestConfig` the messages published in Soluling Cloud, over the application's own messages, so a translation fix or a new language reaches the users without a new build or deployment. Learn more from [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

The locale is not in the URL. It comes from the language chosen in the list (the `NEXT_LOCALE` cookie), or else from the browser's language. So a language that is added only in Soluling Cloud works without a new release.

| File | Description |
| ---- | ----------- |
| `src/i18n/request.ts` | `getRequestConfig`: the locale of the request, and its messages from `loadOtaMessages`, with the English messages under them. The English messages are also the `original` option: a published translation is used only when its English text is the same as in this version of the application. See [Several versions of your app](https://www.soluling.com/Documentation/OTA#versions). |
| `src/app/page.tsx` | The page, a server component. Its language list has the built-in languages and the languages published in Soluling Cloud (`getOtaLanguages`). |
| `src/app/actions.ts` | The server actions: `setLanguage` sets the cookie, and `checkTranslations` calls `refreshOtaMessages`. |
| `src/app/Calculator.tsx`, `LanguageSelect.tsx`, `CheckTranslations.tsx` | The client components, with `useTranslations`. |
| `src/ota.ts` | The project GUID, the options, and the built-in languages. |
| `messages/en.json` | The messages, in next-intl's format, with ICU plurals. |
| `messages/fi.json`, `de.json`, `ja.json` | The application's own translations. |
| `Ota.ntp` | The Soluling project, made from `en.json`. *Home \| Build All* writes `fi.json` and the others next to it. |
| `.env` | `SOLULING_PROJECT_GUID`, the GUID of the Soluling Cloud project. Set it in `.env.local`, which git ignores. It is read on the server only, so it needs no `NEXT_PUBLIC_` prefix. |

## Run

```
npm install
npm run dev
```

Open http://localhost:3000. Without a project GUID, the application uses its own translations: choose the language from the list.

## Get the translations over the air

1. Create a project in Soluling Cloud from `messages/en.json`: on the dashboard, add a project, select the file, and choose *next-intl resource file* as the source type. Add Finnish, German, and Japanese. Or upload `Ota.ntp` from Soluling Desktop (*Translate \| Configure Cloud*, *Publish localized artifacts*), or with `SoluMake upload -artifacts Ota.ntp`.
2. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab, translate, and build the localized files. Copy the project's GUID from the *Overview* tab.
3. Create `.env.local` next to `.env`, and start the application again:

   ```
   SOLULING_PROJECT_GUID=<project-guid>
   ```

4. The server loads the published messages of a language on its first request, and keeps them in memory. The next requests get them at once, and they are checked for newer ones in the background.
5. Change a translation in Soluling Cloud, and build again. Click *Check for new translations*: the server checks at once, and the page shows the new translation.

The manifest on Soluling's CDN can be up to a minute old, so a change can take a minute to arrive. The sample checks once a minute (`revalidate: 60` in `src/ota.ts`); leave that out in your application, and it checks every 5 minutes.

## Languages

A language that you add in Soluling Cloud reaches the users too: add it to the project, translate, and build. The language list shows it, and the published messages are used for it, although the application has no translations of its own for it. A message that the published file doesn't have comes from the application's own translations, and then from English.

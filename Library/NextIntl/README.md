# @soluling/next-intl

Over-the-air translations from [Soluling Cloud](https://www.soluling.com/Documentation/OTA) for [next-intl](https://next-intl.dev) (Next.js): when you translate in Soluling Cloud and publish the project's files, a translation fix or a new language reaches your users without a new build or deployment.

```
npm install @soluling/next-intl
```

```ts
// src/i18n/request.ts
import { getRequestConfig } from 'next-intl/server';
import { loadOtaMessages } from '@soluling/next-intl';

export default getRequestConfig(async () => {
  const locale = 'fi'; // From the URL, a cookie, or the Accept-Language header
  const own = (await import(`../../messages/${locale}.json`)).default;

  return {
    locale,
    messages: await loadOtaMessages('<project GUID>', locale, own),
  };
});
```

`loadOtaMessages` gives the messages of the locale: the ones published in Soluling Cloud over the application's own messages. A namespace that both have is merged, so a message that the published file doesn't have keeps the application's own one. Server components and client components (through `NextIntlClientProvider`) both get the published messages.

A server has no browser storage, and one process serves many users, so the published messages are kept in the server's memory. The first request of a locale waits for the download (at most `timeout`). After that, the messages come from memory at once, and are checked for newer ones in the background once every `revalidate` seconds. When nothing is published for the locale, the download fails, or the project GUID is empty, the application's own messages are used. A locale with a region, such as `fi-FI`, uses the file of `fi` when it has none of its own.

Make the Soluling Cloud project from `messages/en.json`, with *next-intl resource file* as the source type, and turn on *Publish artifacts* on the *Integrations* tab of the project's Manage page. Soluling Cloud publishes `fi.json` and the others in next-intl's format.

## Check for new translations

`refreshOtaMessages` checks Soluling Cloud for newer messages now: those of one locale, or of every locale loaded so far. Call it from a server action, such as for a *Check for new translations* command, and render the page again:

```ts
'use server';

import { revalidatePath } from 'next/cache';
import { refreshOtaMessages } from '@soluling/next-intl';

export async function checkTranslations() {
  await refreshOtaMessages('<project GUID>');
  revalidatePath('/');
}
```

Call `router.refresh()` in the client component after the action, so the page shows the new messages without a reload. You can also call `refreshOtaMessages` from a route handler.

## Languages added later

A language that you add in Soluling Cloud reaches the users too: the published messages are used for it, although the application has no messages of its own for it. Give it the English messages as its own, so that a message not translated yet shows in English:

```ts
import { loadOtaMessages, mergeMessages } from '@soluling/next-intl';

const own = mergeMessages(english, localeMessages); // localeMessages is undefined for a new language
const messages = await loadOtaMessages('<project GUID>', locale, own);
```

`getOtaLanguages` resolves to the published languages, such as `['de', 'fi', 'ja']`, so that the application's language list shows them. Keep the locale out of the URL, or let your routing accept these languages, so that a new language works without a new release:

```ts
import { getOtaLanguages } from '@soluling/next-intl';

const published = await getOtaLanguages('<project GUID>');
```

## Several versions of the application

When the developers change the text of a key but keep the key, such as *Save* to *Save and close*, Soluling Cloud's translation is for the new text, and a version of the application built before the change still has *Save*. Give `loadOtaMessages` the application's original messages, and it uses a published translation only when its original text is the same, and the application's own message for the others:

```ts
const english = (await import('../../messages/en.json')).default;

messages: await loadOtaMessages('<project GUID>', locale, own, { original: english })
```

A fix made in Soluling Cloud reaches all the versions whose text it is. Soluling Cloud publishes the originals when it builds the project; until then the published translations are used as they are.
## Options

The last parameter of `loadOtaMessages`, `refreshOtaMessages`, and `getOtaLanguages`:

| Option | Default | |
| --- | --- | --- |
| `revalidate` | `300` | Seconds between the background checks for newer messages |
| `fileFilter` | the `.json` files | Which published files are the application's: `(fileName) => boolean` |
| `timeout` | `3000` | Milliseconds to wait for the first download |
| `original` | none | The application's original messages, to compare the original texts with |
| `guard` | `true` | Compare the original texts when `original` is given |
| `cdnUrl` | `https://www.soluling.com/artifacts` | The published files on Soluling's CDN, where the manifest is read first |
| `apiUrl` | `https://www.soluling.com/api` | Soluling's API, for the manifest when the CDN doesn't have it |
| `channel` | none | `'staging'`: read the project's staging channel for in-context editing, the files of the in-context editor's **Update page**. Every request then reads the newest build. Only in a staging deployment. See [@soluling/ota](https://www.npmjs.com/package/@soluling/ota#the-staging-channel-of-in-context-editing) |

Each server process keeps its own copy, so with several instances, each one checks on its own, and they can differ for up to `revalidate` seconds.

The manifest and the downloads are in [@soluling/ota](https://www.npmjs.com/package/@soluling/ota), the over-the-air core of Soluling's JavaScript libraries, which npm installs with this package. `mergeMessages(own, published)` is the deep merge that `loadOtaMessages` uses.

See the [next-intl OTA sample](https://github.com/soluling/I18N/tree/master/Samples/NextJs/Driving/next-intl-ota).

## Build and test

```
npm install
npm test
```

The tests run a stand-in for Soluling's CDN and API, so they need no network. Some of them format the merged messages with next-intl's `createTranslator`.

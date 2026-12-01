# @soluling/react-intl

Over-the-air translations from [Soluling Cloud](https://www.soluling.com/Documentation/OTA) for [React Intl](https://formatjs.github.io/docs/react-intl) (react-intl, FormatJS): when you translate in Soluling Cloud and publish the project's files, a translation fix or a new language reaches your users without a new build or deployment.

```
npm install @soluling/react-intl
```

```jsx
import { IntlProvider } from 'react-intl';
import { useOtaMessages } from '@soluling/react-intl';

import fi from './translations/fi.json';
import de from './translations/de.json';

const messages = { fi, de };

function Root({ language }) {
  const { messages: languageMessages, ready } = useOtaMessages('<project GUID>', language, messages[language]);

  if (!ready)
    return null;

  return (
    <IntlProvider locale={language} defaultLocale="en" messages={languageMessages}>
      <App />
    </IntlProvider>
  );
}
```

`useOtaMessages` gives the messages of the language: the ones published in Soluling Cloud, over the application's own messages, which keep the ids that the published file doesn't have. After the first visit, the published messages saved in the browser come at once, and a newer file is checked for in the background once a day and used on the next load. When nothing is published for the language, the first download fails or takes longer than `timeout`, or the project GUID is empty, the application's own messages are used. It loads the messages again when the language changes.

`ready` is false until the messages of the language are loaded: render `IntlProvider` when it is true, so the application doesn't show its own translations first and then the published ones.

Make the Soluling Cloud project from the extracted `en.json`, with *React-Intl resource file* as the source type, and turn on *Publish artifacts* on the *Integrations* tab of the project's Manage page. Soluling Cloud publishes `fi.json` and the others in React Intl's runtime format.

## Check for new translations

The hook also returns `update`, which checks Soluling Cloud for newer messages now and uses them at once, such as for a *Check for new translations* command:

```jsx
const { messages, ready, update } = useOtaMessages(guid, language, own);

<button onClick={update}>Check for new translations</button>
```

## Without the hook

`loadOtaMessages(projectGuid, language, ownMessages, options)` resolves to the same messages, for code outside a component, or before rendering:

```js
import { loadOtaMessages } from '@soluling/react-intl';

const messages = await loadOtaMessages('<project GUID>', 'fi', own.fi);
```

## Languages added later

A language that you add in Soluling Cloud reaches the users too: the published messages are used for it, although the application has no translations of its own for it. `getOtaLanguages` resolves to the published languages, such as `['de', 'fi', 'ja']`, so that the application's language list shows them:

```js
import { getOtaLanguages } from '@soluling/react-intl';

const published = await getOtaLanguages('<project GUID>', { fileFilter: fileName => fileName.endsWith('.json') });
```

## Several versions of the application

When the developers change the text of an id but keep the id, such as *Save* to *Save and close*, Soluling Cloud's translation is for the new text, and a version of the application built before the change still has *Save*. Give the hook the application's original messages, such as the extracted `en.json`, and it uses a published translation only when its original text is the same, and the application's own message for the others:

```jsx
import en from './translations/en.json';    // extracted with formatjs extract

const { messages, ready } = useOtaMessages(guid, language, own[language], { original: en });
```

A fix made in Soluling Cloud reaches all the versions whose text it is. Soluling Cloud publishes the originals when it builds the project; until then the published translations are used as they are.
## Options

The last parameter of `useOtaMessages` and `loadOtaMessages`:

| Option | Default | |
| --- | --- | --- |
| `fileFilter` | the `.json` files | Which published files are the application's: `(fileName) => boolean` |
| `timeout` | `3000` | Milliseconds to wait for the first download |
| `original` | none | The application's original messages, to compare the original texts with |
| `guard` | `true` | Compare the original texts when `original` is given |
| `checkInterval` | a day | Milliseconds between the background checks for newer files; 0 checks on every load |
| `cache` | `true` | Save the files in the browser (localStorage) |
| `cdnUrl` | `https://www.soluling.com/artifacts` | The published files on Soluling's CDN, where the manifest is read first |
| `apiUrl` | `https://www.soluling.com/api` | Soluling's API, for the manifest when the CDN doesn't have it |
| `channel` | none | `'staging'`: read the project's staging channel for in-context editing, the files of the in-context editor's **Update page**, instead of the published files. Only in a staging build. See [@soluling/ota](https://www.npmjs.com/package/@soluling/ota#the-staging-channel-of-in-context-editing) |

The manifest, the browser cache, and the checks are in [@soluling/ota](https://www.npmjs.com/package/@soluling/ota), the over-the-air core of Soluling's JavaScript libraries, which npm installs with this package. React is a peer dependency: the package uses the React of the application, version 16.8 or later.

See the [React Intl OTA sample](https://github.com/soluling/I18N/tree/master/Samples/React/Driving/react-intl-ota).

## Build and test

```
npm install
npm test
```

The tests run a stand-in for Soluling's CDN and API, so they need no network. Some of them render React Intl's `IntlProvider` with the hook in a browser simulated by happy-dom.

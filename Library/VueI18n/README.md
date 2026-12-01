# @soluling/vue-i18n

Over-the-air translations from [Soluling Cloud](https://www.soluling.com/Documentation/OTA) for [Vue I18n](https://vue-i18n.intlify.dev) (Vue 3): when you translate in Soluling Cloud and publish the project's files, a translation fix or a new language reaches your users without a new build or deployment.

```
npm install @soluling/vue-i18n
```

```js
import { createApp } from 'vue';
import { createI18n } from 'vue-i18n';
import { installOta } from '@soluling/vue-i18n';

const i18n = createI18n({ legacy: false, locale: 'fi', fallbackLocale: 'en', messages });
const ota = installOta(i18n, '<project GUID>');     // from the Overview tab of the project's Manage page

// Mount when the messages of the language are loaded
ota.ready.finally(() => {
  createApp(App).use(i18n).provide('ota', ota).mount('#app');
});
```

`installOta` merges the messages published in Soluling Cloud into Vue I18n: they replace the application's own messages of the language, and a key that the published file doesn't have keeps the application's own message. After the first visit, the messages saved in the browser come at once, and a newer file is checked for in the background once a day and used on the next load. When nothing is published for the language, the first download fails or takes longer than `timeout`, or the project GUID is empty, the application's own messages are used.

Make the Soluling Cloud project from the original file, such as `src/locales/en.json`, with *Vue I18n resource file* as the source type, and turn on *Publish artifacts* on the *Integrations* tab of the project's Manage page.

## The controller

`installOta` returns:

| | |
| --- | --- |
| `ready` | Resolves when the messages of the current language are loaded. Mount the application after it, so it doesn't show its own translations first and then the published ones. |
| `load(language)` | Loads the published messages of a language. Call it before switching, so that a language added only in Soluling Cloud has its messages when it is shown. A locale changed without it is loaded too, a moment later. |
| `update()` | Checks Soluling Cloud for newer messages of the current language now and uses them at once, such as for a *Check for new translations* command. |

```js
async function changeLanguage(value) {
  await ota.load(value);
  locale.value = value;
}
```

## Languages added later

A language that you add in Soluling Cloud reaches the users too: its published messages are used, although the application has none of its own for it. `getOtaLanguages` resolves to the published languages, such as `['de', 'fi', 'ja']`, so that the application's language list shows them:

```js
import { getOtaLanguages } from '@soluling/vue-i18n';

const published = await getOtaLanguages('<project GUID>', { fileFilter: fileName => fileName.endsWith('.json') });
```

## Without the controller

`loadOtaMessages(projectGuid, language, options)` resolves to the published messages of a language, or null, for code that gives them to Vue I18n itself.

## Several versions of the application

When the developers change the text of a key but keep the key, such as *Save* to *Save and close*, Soluling Cloud's translation is for the new text, and a version of the application built before the change still has *Save*. `installOta` compares the original texts: it uses a published translation only when its original text is the same as in the application's messages of the original language (`originalLanguage`, by default vue-i18n's `fallbackLocale`), and the application's own message for the others. A fix made in Soluling Cloud reaches all the versions whose text it is.

It needs nothing from you. Soluling Cloud publishes the originals when it builds the project; until then the published translations are used as they are. Set `guard: false` to use them always. `loadOtaMessages` compares only when you give it the `original` messages.
## Options

The last parameter of `installOta` and `loadOtaMessages`:

| Option | Default | |
| --- | --- | --- |
| `fileFilter` | the `.json` files | Which published files are the application's: `(fileName) => boolean` |
| `timeout` | `3000` | Milliseconds to wait for the first download |
| `guard` | `true` | Use a published translation only when its original text is the same as in this version of the application |
| `originalLanguage` | vue-i18n's `fallbackLocale` | The language of the application's original messages |
| `checkInterval` | a day | Milliseconds between the background checks for newer files; 0 checks on every load |
| `cache` | `true` | Save the files in the browser (localStorage) |
| `cdnUrl` | `https://www.soluling.com/artifacts` | The published files on Soluling's CDN, where the manifest is read first |
| `apiUrl` | `https://www.soluling.com/api` | Soluling's API, for the manifest when the CDN doesn't have it |
| `channel` | none | `'staging'`: read the project's staging channel for in-context editing, the files of the in-context editor's **Update page**, instead of the published files. Only in a staging build. See [@soluling/ota](https://www.npmjs.com/package/@soluling/ota#the-staging-channel-of-in-context-editing) |

It needs Vue 3 and Vue I18n 9 or later, in either mode (`legacy: false` or the legacy API). The manifest, the browser cache, and the checks are in [@soluling/ota](https://www.npmjs.com/package/@soluling/ota), the over-the-air core of Soluling's JavaScript libraries, which npm installs with this package. Vue is a peer dependency: the package uses the Vue of the application.

With i18next-vue, use [@soluling/i18next](https://www.npmjs.com/package/@soluling/i18next) instead.

See the [Vue I18n OTA sample](https://github.com/soluling/I18N/tree/master/Samples/Vue/Driving/vue-i18n-ota).

## Build and test

```
npm install
npm test
```

The tests run a stand-in for Soluling's CDN and API, so they need no network, and run Vue I18n with the package.

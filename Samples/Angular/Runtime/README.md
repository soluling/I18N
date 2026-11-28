# Runtime

An Angular application that loads its translations at runtime with [@soluling/angular](https://www.npmjs.com/package/@soluling/angular): one build serves every language, and the translations of the browser's language are loaded before the application starts. Learn more from [Load the translations at runtime](https://www.soluling.com/Guides/Angular#runtime) and the [@soluling/angular reference](https://github.com/soluling/I18N/blob/master/Library/Angular/projects/angular/README.md).

| File | Description |
|---|---|
| `src/main.ts` | Loads the translations with `getTranslations('locale')`, and then starts the application |
| `src/locale/messages.json` | The extracted original strings (`npm run i18nj`) |
| `src/locale/messages.ntp` | The Soluling project. *Home \| Build All* writes `fi.json` and `ja.json` next to `messages.json`. |
| `src/locale/fi.json`, `ja.json` | The translations. `angular.json` copies them to the `locale` folder of the application. |

The `src/locale` folder also has the original strings in the other formats of Angular's extract tool (`messages.xlf`, `messages1.xlf`, `messages.xmb`), for trying them in Soluling.

## Run

```bash
npm install
npm start
```

The application appears in your browser's language if there is a file for it: Finnish or Japanese. Otherwise it shows the original English texts.

# soluling_ota

Over-the-air translations from [Soluling Cloud](https://www.soluling.com/Documentation/OTA) for Flutter apps that use Flutter's own localization: ARB files and `flutter gen-l10n`. When you translate in Soluling Cloud and publish the project's files, a translation fix or a new language reaches your users without a new release.

The translations that Flutter compiles into the app stay as they are. The app downloads the ARB files published in Soluling Cloud, and uses their translations in place of the compiled ones. A message that has no downloaded translation, or whose translation can't be used, shows the compiled one.

## Setup

1. Add the package:

   ```
   flutter pub add soluling_ota
   ```

2. After `flutter gen-l10n` (or `flutter pub get` with `generate: true`), generate the localizations class that uses the downloaded translations:

   ```
   dart run soluling_ota:generate
   ```

   It reads `l10n.yaml`, the template ARB file, and the class that gen-l10n generated, and writes `ota_localizations.dart` next to that class. Run it again when the ARB files change.

3. Start it before `runApp`, and use its delegate and locales in `MaterialApp`:

   ```dart
   import 'package:soluling_ota/soluling_ota.dart';
   import 'l10n/app_localizations.dart';
   import 'l10n/ota_localizations.dart';

   Future<void> main() async {
     WidgetsFlutterBinding.ensureInitialized();
     await SolulingOta.init('<project GUID>');
     runApp(const MyApp());
   }

   MaterialApp(
     localizationsDelegates: [
       OtaLocalizations.delegate,                  // in place of AppLocalizations.delegate
       ...GlobalMaterialLocalizations.delegates,
     ],
     supportedLocales: OtaLocalizations.supportedLocales,
     ...
   );
   ```

   `OtaLocalizations.localizationsDelegates` is `AppLocalizations.localizationsDelegates` with the delegate replaced, if you use that list.

The rest of the app doesn't change: `AppLocalizations.of(context)!.title` gives the downloaded translation when there is one.

Make the Soluling Cloud project from the template ARB file, such as `lib/l10n/app_en.arb`, with *Flutter resource file* as the source type, and turn on *Publish artifacts* on the *Integrations* tab of the project's Manage page. Soluling Cloud publishes `app_fi.arb` and the others.

## When the translations change

`SolulingOta.init` uses the translations downloaded before at once, and checks for newer ones in the background once a day (`checkInterval`). Newer translations are used on the next start, so the texts don't change while the user works. On the first start, when nothing is downloaded yet, it waits for the download at most `timeout`, and uses the compiled translations if it takes longer.

`SolulingOta.instance.update()` checks now and uses newer translations at once, such as for a *Check for new translations* command. Wrap `MaterialApp` in a `ListenableBuilder` of `SolulingOta.instance`, so that the app is built again with the new translations:

```dart
ListenableBuilder(
  listenable: SolulingOta.instance,
  builder: (context, _) => MaterialApp(...),
)
```

## Languages added later

A language that you add in Soluling Cloud reaches the users too. `OtaLocalizations.supportedLocales` has the app's own locales and the languages published in Soluling Cloud, so the app can show them. A message that the new language has no translation for shows the template's text.

## What is used

A downloaded translation is formatted at run time, with the same rules as the compiled code: placeholders, `plural` with the plural categories of the language, `select`, and the number and date formats of the placeholders' metadata. A translation is not used, and the compiled one is shown, when:

- it can't be parsed;
- it has a placeholder that the original doesn't have, so it has no value;
- it is the translation of another version's text. When the developers change the text of a message but keep its id, Soluling Cloud's translation is for the new text, and an older version of the app still has the old one. Soluling Cloud publishes the original ARB file too, and a translation is used only when its original text is the same as in this version of the app.

## Options

| Option | Default | |
| --- | --- | --- |
| `checkInterval` | a day | The time between the background checks for newer files; `Duration.zero` checks on every start |
| `timeout` | 3 seconds | How long the first start waits for the first download |
| `cacheDir` | `soluling_ota/<project GUID>` in the app's support directory | Where the downloaded files are kept |
| `cdnUrl` | `https://www.soluling.com/artifacts` | The published files on Soluling's CDN, where the manifest is read first |
| `apiUrl` | `https://www.soluling.com/api` | Soluling's API, for the manifest when the CDN doesn't have it |

The package works on Android, iOS, macOS, Windows, and Linux. It keeps the files on the device, so it doesn't work on the web: a Flutter web app can't save them.

See the [Flutter OTA sample](https://github.com/soluling/I18N/tree/master/Samples/Flutter/Ota).

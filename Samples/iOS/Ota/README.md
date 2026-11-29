# Ota

The iOS Driving sample with over-the-air (OTA) translation updates from Soluling Cloud. It is the [Driving](../Driving) sample plus `SolulingOta`, Soluling's Swift package (`https://github.com/soluling/I18N`): when you change a translation in Soluling Cloud and publish the files, the application gets it without a new release. Learn more from [Update the translations over the air](https://www.soluling.com/Guides/iOS#ota) and [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File | Description |
| ---- | ----------- |
| `Ota/OtaApp.swift` | `SolulingOta.initialize` when the project GUID is set. Its `onUpdated` makes the view again when new translations arrive, so they show at once. *Check for new translations* calls `SolulingOta.update(force: true)`. |
| `Ota/ContentView.swift` | The view. Its texts are keys of the String Catalog, and SolulingOta returns their downloaded translations. |
| `Ota/Localizable.xcstrings` | The String Catalog: the strings, plurals, comments, and the built-in Finnish, German, and Japanese translations. This is what Soluling Cloud translates and publishes. |
| `Ota.xcconfig`, `Ota/Info.plist` | The project GUID: `SOLULING_PROJECT_GUID` from `Local.xcconfig`, which stays out of git, goes to the `SolulingProjectGuid` key of the Info.plist. |
| `Ota.ntp` | The Soluling project, made from `Localizable.xcstrings`. |

## Run

Open `Ota.xcodeproj` in Xcode 16 or later. Xcode downloads the SolulingOta package from GitHub. Run the application on a simulator or a device. Without a project GUID, it uses its built-in translations; change the language of the device, or set *App Language* in *Product* > *Scheme* > *Edit Scheme*, *Run* > *Options*, to see them.

## Get the translations over the air

1. Create a project in Soluling Cloud from `Ota/Localizable.xcstrings`: on the dashboard, add a project and select the file. Soluling Cloud reads the Finnish, German, and Japanese translations from it. Or upload `Ota.ntp` from Soluling Desktop (*Translate \| Configure Cloud*, *Publish localized artifacts*), or with `SoluMake upload -artifacts Ota.ntp`.
2. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab (an uploaded `Ota.ntp` has it on already), translate, and build the localized files. Soluling Cloud publishes the String Catalog, which contains every language. Copy the project's GUID from the *Overview* tab.
3. Create `Local.xcconfig` next to `Ota.xcconfig`, and run the application again:

   ```
   SOLULING_PROJECT_GUID = <project-guid>
   ```

4. The application checks Soluling Cloud when it starts, downloads the published catalog, and uses the strings of the user's language from it. When it gets new translations, it makes the view again, so they show at once.
5. Change a translation in Soluling Cloud, and build again. Tap *Check for new translations*: the screen shows the new translation.

The manifest on Soluling's CDN can be up to a minute old, so a change can take a minute to arrive. The sample checks every time it starts (`checkInterval = 0`); leave that out in your application, and it checks once a day. The downloaded files are kept in the application's Application Support folder, so the next start uses them at once, even without a connection.

Images are built into the application, so only the strings are updated over the air: the Finnish flag stays as it was built. The application's name on the home screen is the built-in one too.

## Languages

The library uses the user's first preferred language, which follows the device and the per-app language. A language that you add only in Soluling Cloud works too: add it to the project, translate, and build, and the application gets it without a new release.

A webhook can't reach an application on a device, so the application checks by itself instead.

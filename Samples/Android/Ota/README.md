# Ota

The Android Driving sample with over-the-air (OTA) translation updates from Soluling Cloud. It is the [Driving](../Driving) sample plus `SolulingOta` of Soluling's Android library (`com.soluling:ota` on Maven Central): when you change a translation in Soluling Cloud and publish the files, the application gets it without a new release. Learn more from [Update the translations over the air](https://www.soluling.com/Guides/Android#ota) and [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File | Description |
| ---- | ----------- |
| `app/build.gradle.kts` | The `com.soluling:ota` dependency, and the project GUID from `local.properties` as `BuildConfig.SOLULING_PROJECT_GUID`. |
| `app/src/main/kotlin/.../DrivingApplication.kt` | `SolulingOta.initialize` when the GUID is set. Its listener recreates the activity on the screen when new translations arrive. |
| `app/src/main/kotlin/.../DrivingActivity.kt` | `SolulingOta.wrap` in `attachBaseContext`, so `getString`, `getQuantityString`, and the texts of the layout use the downloaded translations. *Check for new translations* calls `SolulingOta.update(true)`. |
| `app/src/main/res/values/strings.xml` | The strings. These are what Soluling Cloud translates and publishes. |
| `Ota.ntp` | The Soluling project, made from `settings.gradle.kts`. *Home \| Build All* writes `values-fi/strings.xml` and the other localized resources, which are built into the application. |

## Run

Open the folder in Android Studio, and run the application, or build it from the command line:

```
gradlew assembleDebug
```

Without a project GUID, the application uses its built-in Finnish, German, and Japanese translations. Change the device's language to see them.

## Get the translations over the air

1. Create a project in Soluling Cloud from `app/src/main/res/values/strings.xml`: on the dashboard, add a project, select the file, and choose *Android resource file (.xml)* as the source type. Add Finnish, German, and Japanese, or any languages you like.

   Or upload `Ota.ntp` from Soluling Desktop (*Translate \| Configure Cloud*, *Publish localized artifacts*), or with `SoluMake upload -artifacts Ota.ntp`.
2. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab (an uploaded `Ota.ntp` has it on already), translate, and build the localized files. Copy the project's GUID from the *Overview* tab.
3. Add the GUID to `local.properties`, which stays out of git, and run the application again:

   ```
   soluling.projectGuid=<project-guid>
   ```

4. The application checks Soluling Cloud when it starts, and downloads the published `strings.xml` of the device's language. When it gets new translations, it recreates the activity, so they show at once.
5. Change a translation in Soluling Cloud, and build again. Tap *Check for new translations*: the screen shows the new translation.

The manifest on Soluling's CDN can be up to a minute old, so a change can take a minute to arrive. The sample checks every time it starts (`setCheckInterval(0)`); leave that out in your application, and it checks once a day. The downloaded files are kept in the application's files folder, so the next start uses them at once, even without a connection.

Layouts and images are built into the application, so only the strings are updated over the air: the Finnish flag stays as it was built. The application's name on the launcher is the built-in one too. Android also sets an activity's title from the manifest with the built-in strings, so `DrivingActivity` sets it again with `getString(R.string.app_name)`, which gets the downloaded translation.

## Languages

The library downloads the published translations of the user's first language that Soluling Cloud publishes, from the device's languages or the per-app language on Android 13 and later, unless the application has a language built in that the user lists before it. A language that you add only in Soluling Cloud works too: the application doesn't have to have a `values-<language>` folder for it.

A string that isn't translated yet comes from the application, in the built-in language that Android chooses from the user's languages, as the images do. With Svenska and Suomi on the device and a partly translated Swedish, the rest is in Finnish, and so is the flag; with Svenska and English, they are in English. For a country, such as `de-DE`, the library downloads the country's file and the language's (`de`): a string comes from `de-DE`, then `de`, then the application.

A webhook can't reach an application on a device, so the application checks by itself instead. To try another Soluling Cloud, such as a development one, set `soluling.apiUrl` and `soluling.cdnUrl` in `local.properties`.

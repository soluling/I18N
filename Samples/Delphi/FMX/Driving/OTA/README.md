# OTA

The FireMonkey Driving sample with over-the-air (OTA) translation updates from Soluling Cloud. It is the [Localized](../Localized) sample - the translations of every language in a multilingual resource (`NtLangRes.ntres`) embedded in the application - plus the `NtResourceOta` unit of Soluling's Delphi library. When you change a translation in Soluling Cloud and publish the files, the application downloads the changed language file (`.ntlang`) in the background and uses it from the next start, without a new release. Learn more from [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File        | Description |
| ----------- | ----------- |
| `Ota.dpr`   | `SOLULING_PROJECT_GUID`, the GUID of your Soluling Cloud project, and the OTA calls: `TNtResourceOta.Initialize` and `TNtResourceOta.UpdateAsync` before the forms are created. Empty: only the embedded translations are used. |
| `Unit1.pas` | The form. *Help \| Check for new translations* checks at once and shows the result. |
| `Ota.ntp`   | The Soluling project. Its output is *Both*: *Home \| Build All* writes `NtLangRes.ntres`, which the application embeds, and a language file for each language, such as `fi.ntlang`, which Soluling Cloud publishes. |

`NtResourceOta` needs Delphi XE8 or later, and works on every FireMonkey platform.

## Run

Open `Ota.dproj` in RAD Studio, build `Ota.ntp` in Soluling, and build the application: the build embeds `NtLangRes.ntres`. Run it, and choose *File \| Language* to change the language.

The Soluling project scans the Win32 and Win64 builds. To localize the other platforms of the project too, add their Release builds to the source's scanned files in Soluling.

## Get the translations over the air

1. Build the application (Release).
2. Upload the project with its artifacts, so Soluling Cloud can build and publish the language files:

   ```
   SoluMake upload -artifacts -username:<email> -password:<password> Ota.ntp
   ```

3. In Soluling Cloud, copy the project's GUID from the *Overview* tab of its *Manage* page.
4. Set `SOLULING_PROJECT_GUID` in `Ota.dpr`, and build and run the application. It downloads the published language files to its data folder: `%LOCALAPPDATA%\Soluling\Ota\Ota\<GUID>` on Windows, and a folder of the application's own on Android, iOS, and macOS.
5. Change a translation and upload the project again. Choose *Help \| Check for new translations*, and start the application again: it shows the new translation.

Downloaded files are used from the next start, so the translations of a running application don't change under it. A language that only the downloaded files have is in the language list from the next start too.

The sample checks on every start (`TNtResourceOta.CheckInterval := 0`). Leave that out in your application, and it checks once a day.

## How fast a change arrives

After you upload, Soluling Cloud builds and publishes the language files, which takes from a few seconds to a minute. The manifest on the CDN, which lists the published files, can then be up to a minute old. The application downloads a changed file when it starts, or when you choose *Help \| Check for new translations*, and uses it from the next start.

The application runs on each user's computer or phone, so Soluling can't tell it about a new build, the way a webhook tells a server application. It checks for itself - in your application once a day, when you leave `CheckInterval` out.

## Versions

A language file contains the forms of the application it was built for, so a downloaded file is used only when it was built for the same version as the application's own translations. Soluling writes the version of the Delphi project (*Project \| Options \| Version Info*, `FileVersion`; on Android `versionName`) to the language files and to `NtLangRes.ntres`. When you change the forms, increase the version, build the Soluling project and the application, and upload the project again: users of the older version keep their translations, and the new version gets its own.

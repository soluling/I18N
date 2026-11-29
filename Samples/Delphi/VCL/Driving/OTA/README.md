# OTA

The Driving sample with over-the-air (OTA) translation updates from Soluling Cloud. It is the [Multilingual](../Multilingual) sample - resource DLLs and a runtime language change - plus the `NtOta` unit of Soluling's Delphi library. When you change a translation in Soluling Cloud and publish the files, the application downloads the changed resource DLL in the background, without a new release. Learn more from [Update the translations over the air](https://www.soluling.com/Guides/DelphiVCL#ota) and [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File        | Description |
| ----------- | ----------- |
| `Ota.dpr`   | `SOLULING_PROJECT_GUID`, the GUID of your Soluling Cloud project, and the OTA calls: `TNtOta.Initialize` and `TNtOta.UpdateAsync` before the forms are created. Empty: only the installed resource DLLs are used. |
| `Unit1.pas` | The form. *Help \| Check for new translations* checks at once and shows the result. |
| `Ota.ntp`   | The Soluling project. *Home \| Build All* writes the Finnish resource DLL, `Ota.fi`, next to `Ota.exe`. |

`NtOta` needs Delphi XE8 or later.

## Run

Open `Ota.dproj` in RAD Studio, build it, and build `Ota.ntp` in Soluling. Run `Ota.exe`, and choose *File \| Language* to change the language.

Without a project GUID, the application works as the Multilingual sample: it uses the resource DLLs next to it.

## Get the translations over the air

Soluling Cloud builds the resource DLLs it publishes, so it needs the application file. It gets it when you upload the project with its artifacts.

1. Build `Ota.exe` (Release).
2. In Soluling Desktop, open `Ota.ntp`, choose *Translate \| Configure Cloud*, check *Publish localized artifacts*, and upload the project. Or upload from the command line with your Soluling Cloud user name and password:

   ```
   SoluMake upload -artifacts -username:<email> -password:<password> Ota.ntp
   ```

   Then `Ota.exe` is uploaded with the project file, and Soluling Cloud builds and publishes the resource DLLs.
3. In Soluling Cloud, copy the project's GUID from the *Overview* tab of its *Manage* page.
4. Set `SOLULING_PROJECT_GUID` in `Ota.dpr`, and build and run the application. It downloads the published `Ota.fi` to `%LOCALAPPDATA%\Soluling\Ota\Ota\<GUID>`.
5. Change a translation and upload the project again: Soluling Cloud builds and publishes the resource DLLs again whenever you upload. Choose *Help \| Check for new translations*, and start the application again: it shows the new translation.

A new translation of the language in use is used from the next start: Windows keeps the loaded resource DLL in use. A new language is in the language list at once after it has been downloaded. Add a language to the project, translate it, and upload again: the language list of the running application has it after the next check.

The sample checks on every start (`TNtOta.CheckInterval := 0`). Leave that out in your application, and it checks once a day.

## How fast a change arrives

After you upload, Soluling Cloud builds and publishes the resource DLLs, which takes from a few seconds to a minute. The manifest on the CDN, which lists the published files, can then be up to a minute old. The application downloads a changed file when it starts, or when you choose *Help \| Check for new translations*, and uses a new translation of the language in use from the next start.

The application runs on each user's computer, so Soluling can't tell it about a new build, the way a webhook tells a server application. It checks for itself - in your application once a day, when you leave `CheckInterval` out.

## Versions

A resource DLL contains the forms of the application it was built for, so a downloaded resource DLL is used only when its version is the same as the application's. The project includes version information (1.0.0.0). When you change the forms, increase the version, build, and upload the project again: users of the older version keep their resource DLLs, and the new version gets its own.

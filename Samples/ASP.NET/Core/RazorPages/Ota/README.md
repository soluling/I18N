# OTA

The ASP.NET Core Razor Pages Driving sample with over-the-air (OTA) translation updates from Soluling Cloud. It is the [Driving](../Driving) sample plus `AddSolulingOta` of Soluling's ASP.NET library (`Soluling.AspNet`): when you change a translation in Soluling Cloud and publish the files, the running application uses it within a minute, without a new deployment. Learn more from [Update the translations over the air](https://www.soluling.com/Guides/AspNetCore#ota) and [Over-the-air updates](https://www.soluling.com/Documentation/OTA).

| File | Description |
| ---- | ----------- |
| `Program.cs` | `AddSolulingOta` when `Soluling:ProjectGuid` is set, and `MapSolulingOta`, the endpoint of the optional webhook. |
| `appsettings.json` | `Soluling:ProjectGuid`, the GUID of your Soluling Cloud project, and `Soluling:WebhookSecret`. Empty: only the application's own translations are used. |
| `Resources/Pages.Index.resx`, `Pages.IndexModel.resx` | The page's and the page model's strings. The files are named with dots (`Pages.Index.resx` for `Pages/Index.cshtml`), which ASP.NET Core supports as well as folders: a published file named like that matches the page however it was uploaded to Soluling Cloud. |
| `Ota.ntp` | The Soluling project. *Home \| Build All* writes the Finnish and German files, such as `Resources/Pages.Index.fi.resx`, which the build compiles into satellite assemblies. |

## Run

Build `Ota.ntp` in Soluling, or with `SoluMake build Ota.ntp`, then run the application:

```bash
dotnet run
```

Open `http://localhost:59083/?culture=fi` and `?culture=de`, or use the links on the page. Without a project GUID, the application uses its own translations, the satellite assemblies.

## Get the translations over the air

1. Create a project in Soluling Cloud from the two resource files, with Finnish and German as the target languages. Upload `Resources/Pages.Index.resx` on the dashboard, or with SoluCLI, and add `Pages.IndexModel.resx` to the same project:

   ```bash
   solucli project create-source Resources/Pages.Index.resx --original-language en --target-languages "fi;de"
   solucli project add-source <project-id> Resources/Pages.IndexModel.resx
   ```

   Or upload `Ota.ntp` from Soluling Desktop (*Translate \| Configure Cloud*, *Publish localized artifacts*), or with `SoluMake upload -artifacts`.
2. On the project's *Manage* page, turn on *Publish artifacts* on the *Integrations* tab (an uploaded `Ota.ntp` has it on already), translate, and build the localized files. Copy the project's GUID from the *Overview* tab.
3. Give the GUID to the application, for example with user secrets, so it stays out of git:

   ```bash
   dotnet user-secrets set Soluling:ProjectGuid <project-guid>
   ```

4. Run the application. It downloads the published `.resx` files at once, and checks for changed ones every minute.
5. Change a translation in Soluling Cloud, and build again. Reload the page after a minute or two: it shows the new translation.

The sample checks every minute (`UpdateInterval`), and the manifest on the CDN can be up to a minute old, so a change takes a minute or two to appear. Reloading before that doesn't help: the page shows what the application has downloaded. Leave `UpdateInterval` out in your application, and it checks every 30 minutes. The downloaded files are kept in `%LOCALAPPDATA%\Soluling\Ota\<GUID>`, so a restart uses them at once, even when Soluling Cloud can't be reached.

## Within seconds with a webhook

A webhook tells the application at once when a build is published, so a change appears within seconds instead of a minute or two. Soluling calls the webhook from the internet, so the application needs a public https address: on your own machine, use a tunnel.

1. Give the application a public address. In Visual Studio, create a dev tunnel (the *Dev Tunnels* menu of the run button) with public access, and run the application: its address is like `https://abc123-59083.euw.devtunnels.ms`. Without Visual Studio, use the dev tunnel CLI or ngrok:

   ```bash
   devtunnel host -p 59083 --allow-anonymous
   ngrok http 59083
   ```

   For a deployed application, use its own address.
2. In Soluling Cloud, open the project's *Manage* page, and on the *Integrations* tab, under *Webhooks*, enter `https://<public-address>/soluling/ota` as the *URL*, select the *Build finished* event, and click *Add webhook*.
3. Click the webhook's *Details*, *Show* its secret, and copy it. Give it to the application, and restart it:

   ```bash
   dotnet user-secrets set Soluling:WebhookSecret <secret>
   ```

   On a server, use an application setting or the `Soluling__WebhookSecret` environment variable instead.
4. Click *Test*. *Details* shows the result: *Delivered* means the application answered and checked for new translations. The application's log shows `Soluling OTA: translations updated by a webhook call` when the check found new files.
5. Change a translation, and build. Reload the page a few seconds later: it shows the new translation.

`MapSolulingOta` answers only calls signed with the secret, and isn't there (404) without one. In your application, leave `UpdateInterval` out: with a webhook, it then checks by itself only once an hour, in case a call didn't arrive.

## Languages

The application accepts the languages of its satellite assemblies, Finnish and German, and the languages published in Soluling Cloud (`UseRequestLocalizationWithAvailableLanguages`). Add a language to the project in Soluling Cloud, translate it, and build: the running application downloads it, accepts it as a request culture, and lists it in the language links, without a new deployment. In your own application, call `AddSolulingOtaLanguages` on your `RequestLocalizationOptions` if you set them up yourself.

To try another Soluling Cloud, such as a development one, set `Soluling:ApiUrl` and `Soluling:CdnUrl`.

using System.Reflection;
using Microsoft.AspNetCore.Mvc.Razor;
using Soluling.AspNet;

// The Driving sample with over-the-air (OTA) translation updates from Soluling Cloud. Set the GUID
// of your Soluling Cloud project in Soluling:ProjectGuid (appsettings.json, user secrets, or the
// Soluling__ProjectGuid environment variable). Without it, the application uses only its own
// translations, the satellite assemblies. See README.md.
var builder = WebApplication.CreateBuilder(args);

// The resources are in Resources, named with dots: Pages.Index.resx for Pages/Index.cshtml.
// Published files named like that match however they were uploaded to Soluling Cloud.
builder.Services.AddLocalization(options => options.ResourcesPath = "Resources");

var projectGuid = builder.Configuration["Soluling:ProjectGuid"];

if (!string.IsNullOrEmpty(projectGuid))
{
  builder.Services.AddSolulingOta(projectGuid, options =>
  {
    // Check every minute, so you see a change soon when you try the sample. Leave it out in your
    // application: the default checks every 30 minutes.
    options.UpdateInterval = TimeSpan.FromMinutes(1);

    // With a webhook (Build finished) calling POST /soluling/ota, a change is used within seconds
    options.WebhookSecret = builder.Configuration["Soluling:WebhookSecret"];

    // Another Soluling Cloud, such as a development one. Leave them out for soluling.com.
    if (!string.IsNullOrEmpty(builder.Configuration["Soluling:ApiUrl"]))
      options.ApiUrl = builder.Configuration["Soluling:ApiUrl"];

    if (!string.IsNullOrEmpty(builder.Configuration["Soluling:CdnUrl"]))
      options.CdnUrl = builder.Configuration["Soluling:CdnUrl"];
  });
}

builder.Services.AddRazorPages()
  .AddViewLocalization(LanguageViewLocationExpanderFormat.Suffix)
  .AddDataAnnotationsLocalization();

var app = builder.Build();

// The languages of the deployed satellite assemblies, and English as the original language. The
// language comes from ?culture=fi, the culture cookie, or the browser.
app.UseRequestLocalizationWithAvailableLanguages(Assembly.GetExecutingAssembly().Location, "en");

app.UseStaticFiles();
app.MapRazorPages();

if (!string.IsNullOrEmpty(projectGuid))
  app.MapSolulingOta();  // Answers only calls signed with Soluling:WebhookSecret, and is not there without one

app.Run();

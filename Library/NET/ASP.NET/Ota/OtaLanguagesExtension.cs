using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using Microsoft.AspNetCore.Builder;
using Microsoft.Extensions.DependencyInjection;

namespace Soluling.AspNet
{
  /// <summary>
  /// Adds the languages published in Soluling Cloud to the request localization, so a language added
  /// there after the application was deployed can be selected without a new deployment.
  /// </summary>
  public static class OtaLanguagesExtension
  {
    /// <summary>
    /// Adds the languages of the over-the-air translations (<see cref="OtaStore.Languages"/>) to the
    /// supported cultures and UI cultures of the options, and keeps adding the languages of later
    /// updates. The cultures the options have now stay, so the application's own languages are
    /// always there. Does nothing when over-the-air updates are not on
    /// (<see cref="OtaServiceCollectionExtension.AddSolulingOta"/>).
    /// <code>
    /// var options = new RequestLocalizationOptions { ... };
    /// app.UseRequestLocalization(options.AddSolulingOtaLanguages(app.Services));
    /// </code>
    /// UseRequestLocalizationWithAvailableLanguages and UseRequestLocalizationWithConfiguredLanguages
    /// call it themselves.
    /// </summary>
    /// <param name="options">The request localization options.</param>
    /// <param name="services">The application's services, such as app.Services.</param>
    /// <returns>The options.</returns>
    public static RequestLocalizationOptions AddSolulingOtaLanguages(this RequestLocalizationOptions options, IServiceProvider services)
    {
      var store = services.GetService<OtaStore>();

      if (store == null)
        return options;

      var ownCultures = options.SupportedCultures?.ToList() ?? new List<CultureInfo>();
      var ownUICultures = options.SupportedUICultures?.ToList() ?? new List<CultureInfo>();

      void Update()
      {
        var languages = store.Languages;

        // New lists, not changes to the old ones: a request may be reading them at the same time
        options.SupportedCultures = Merge(ownCultures, languages);
        options.SupportedUICultures = Merge(ownUICultures, languages);
      }

      store.Changed += Update;
      Update();

      return options;
    }

    private static List<CultureInfo> Merge(List<CultureInfo> own, IReadOnlyList<CultureInfo> published)
    {
      var result = new List<CultureInfo>(own);

      foreach (var culture in published)
        if (!result.Any(existing => string.Equals(existing.Name, culture.Name, StringComparison.OrdinalIgnoreCase)))
          result.Add(culture);

      return result;
    }
  }
}

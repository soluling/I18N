using System.Globalization;
using System.Text.RegularExpressions;

namespace Variant
{
  internal static class Program
  {
    /// <summary>
    ///  The main entry point for the application.
    ///  Usage: Variant.exe [variant]
    ///  Without a parameter the application runs in English, Finnish or German depending on the
    ///  regional settings of the machine. With a parameter, such as siemens, it runs in the same
    ///  language but uses the variant: fi-siemens, de-siemens or en-siemens.
    /// </summary>
    [STAThread]
    static void Main(string[] args)
    {
      // The language comes from the regional settings: fi-FI gives fi, de-AT gives de. The original
      // language, English, is used if there is no satellite assembly for the language.
      var language = CultureInfo.CurrentCulture.TwoLetterISOLanguageName;

      if (!HasSatelliteAssembly(language))
        language = "en";

      CultureInfo culture = new CultureInfo(language);

      if (args.Length > 0)
      {
        // A variant code has 5-8 letters (a-z) or digits, such as siemens
        var variant = args[0].ToLowerInvariant();

        if (Regex.IsMatch(variant, "^[a-z0-9]{5,8}$"))
          culture = new VariantCulture(language, variant);
        else
          MessageBox.Show($"\"{args[0]}\" is not a variant. A variant has 5-8 letters (a-z) or digits, such as siemens.");
      }

      // Only the user interface language changes. Numbers and dates are still formatted using the
      // regional settings. The resource manager looks for fi-siemens, then fi and then English.
      CultureInfo.DefaultThreadCurrentUICulture = culture;
      Thread.CurrentThread.CurrentUICulture = culture;

      ApplicationConfiguration.Initialize();
      Application.Run(new Form1());
    }

    /// <summary>
    ///  Checks if the application has been translated to the language: fi\Variant.resources.dll exists.
    /// </summary>
    private static bool HasSatelliteAssembly(string language)
    {
      var assemblyName = typeof(Program).Assembly.GetName().Name;
      return File.Exists(Path.Combine(AppContext.BaseDirectory, language, assemblyName + ".resources.dll"));
    }
  }
}

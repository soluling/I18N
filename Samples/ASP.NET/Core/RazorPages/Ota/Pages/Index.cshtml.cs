using System.Globalization;
using Microsoft.AspNetCore.Mvc;
using Microsoft.AspNetCore.Mvc.RazorPages;
using Microsoft.Extensions.Localization;
using Soluling;
using Soluling.AspNet;

namespace RazorOta.Pages
{
  public class IndexModel : PageModel
  {
    [BindProperty]
    public double Distance { get; set; } = 100;

    [BindProperty]
    public double Speed { get; set; } = 55;

    public string Message { get; set; }

    // The Soluling Cloud project, or null when the translations come only from the application
    public string ProjectGuid { get; }

    // The languages of the language links: the application's own, and the ones published in
    // Soluling Cloud, such as a language added there after this deployment
    public List<CultureInfo> Languages { get; }

    private readonly IStringLocalizer localizer;

    // AddSolulingOta replaces the localizer factory, so this localizer uses the published
    // translations first, like the page's IViewLocalizer
    public IndexModel(IStringLocalizer<IndexModel> localizer, IConfiguration configuration, IServiceProvider services)
    {
      this.localizer = localizer;

      var guid = configuration["Soluling:ProjectGuid"];
      ProjectGuid = string.IsNullOrEmpty(guid) ? null : guid;

      Languages = new[] { "en", "fi", "de" }.Select(CultureInfo.GetCultureInfo).ToList();

      // OtaStore is there only with AddSolulingOta
      foreach (var language in services.GetService<OtaStore>()?.Languages ?? [])
        if (!Languages.Any(existing => existing.Name == language.Name))
          Languages.Add(language);
    }

    public void OnGet()
    {
      Message = localizer["Enter values and click Calculate."];  //loc This is a comment
    }

    public void OnPost()
    {
      Message = "";

      if (Speed > 0)
      {
        double time = Distance/Speed;
        int hours = (int)time;
        int minutes = (int)Math.Round(60*(time - hours));

        Message = MultiPattern.FormatMulti(localizer["Driving time is{plural, zero { } one { {0} hour } other { {0} hours }}{plural, one {{0} minute} other {{0} minutes}}"], hours, minutes);  //loc 0: Hours or minutes
      }
    }
  }
}

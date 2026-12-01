using System;
using Microsoft.AspNetCore.Builder;
using Microsoft.AspNetCore.Hosting;
using Microsoft.AspNetCore.Http;
using Microsoft.Extensions.DependencyInjection;
using Microsoft.Extensions.Options;

namespace Soluling.AspNet
{
  /// <summary>
  /// The staging channel of in-context editing (<see cref="OtaOptions.Channel"/>): puts a middleware
  /// first in the application's pipeline that checks the staging manifest before a page request
  /// (<see cref="OtaUpdateService.CheckStagingAsync"/>), so a reviewer's reload after the in-context
  /// editor's Update page shows the new translations. Added by
  /// <see cref="OtaServiceCollectionExtension.AddSolulingOta"/>; without the staging channel the
  /// middleware only passes the request on.
  /// </summary>
  internal class OtaStagingStartupFilter : IStartupFilter
  {
    public Action<IApplicationBuilder> Configure(Action<IApplicationBuilder> next)
    {
      return app =>
      {
        var options = app.ApplicationServices.GetRequiredService<IOptions<OtaOptions>>().Value;

        if (options.IsStaging)
        {
          app.Use(async (context, nextMiddleware) =>
          {
            if (IsPageRequest(context.Request))
              await context.RequestServices.GetRequiredService<OtaUpdateService>().CheckStagingAsync(context.RequestAborted);

            await nextMiddleware();
          });
        }

        next(app);
      };
    }

    // A page: a GET that accepts HTML. Not the images, scripts, styles, and API calls of the page.
    private static bool IsPageRequest(HttpRequest request)
    {
      return HttpMethods.IsGet(request.Method) &&
        request.Headers.Accept.ToString().Contains("text/html", StringComparison.OrdinalIgnoreCase);
    }
  }
}

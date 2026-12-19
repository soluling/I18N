using System.Globalization;

namespace Variant
{
  /// <summary>
  ///  A language with a variant, such as fi-siemens. .NET does not create cultures for variant
  ///  languages: new CultureInfo("fi-siemens") throws CultureNotFoundException. This culture is the
  ///  language, fi, but has the name of the variant language. The resource manager uses the name to
  ///  find the satellite assembly, fi-siemens\Variant.resources.dll, and falls back to the parent,
  ///  fi, for the strings that the variant does not have.
  /// </summary>
  public class VariantCulture : CultureInfo
  {
    private readonly string name;
    private readonly CultureInfo parent;

    public VariantCulture(string language, string variant) : base(language)
    {
      name = language + "-" + variant;
      parent = new CultureInfo(language);
    }

    public override string Name => name;

    public override CultureInfo Parent => parent;
  }
}

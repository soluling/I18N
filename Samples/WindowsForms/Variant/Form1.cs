using System.Globalization;

namespace Variant
{
  public partial class Form1 : Form
  {
    public Form1()
    {
      InitializeComponent();
    }

    private void Form1_Load(object sender, EventArgs e)
    {
      languageLabel.Text = String.Format(Resources.Language, CultureInfo.CurrentUICulture.Name);
    }
  }
}

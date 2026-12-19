namespace Variant
{
  partial class Form1
  {
    /// <summary>
    ///  Required designer variable.
    /// </summary>
    private System.ComponentModel.IContainer components = null;

    /// <summary>
    ///  Clean up any resources being used.
    /// </summary>
    /// <param name="disposing">true if managed resources should be disposed; otherwise, false.</param>
    protected override void Dispose(bool disposing)
    {
      if (disposing && (components != null))
      {
        components.Dispose();
      }
      base.Dispose(disposing);
    }

    #region Windows Form Designer generated code

    /// <summary>
    ///  Required method for Designer support - do not modify
    ///  the contents of this method with the code editor.
    /// </summary>
    private void InitializeComponent()
    {
      System.ComponentModel.ComponentResourceManager resources = new System.ComponentModel.ComponentResourceManager(typeof(Form1));
      welcomeLabel = new Label();
      signInButton = new Button();
      cartButton = new Button();
      checkoutButton = new Button();
      supportButton = new Button();
      priceLabel = new Label();
      languageLabel = new Label();
      SuspendLayout();
      // 
      // welcomeLabel
      // 
      resources.ApplyResources(welcomeLabel, "welcomeLabel");
      welcomeLabel.Name = "welcomeLabel";
      // 
      // signInButton
      // 
      resources.ApplyResources(signInButton, "signInButton");
      signInButton.Name = "signInButton";
      signInButton.UseVisualStyleBackColor = true;
      // 
      // cartButton
      // 
      resources.ApplyResources(cartButton, "cartButton");
      cartButton.Name = "cartButton";
      cartButton.UseVisualStyleBackColor = true;
      // 
      // checkoutButton
      // 
      resources.ApplyResources(checkoutButton, "checkoutButton");
      checkoutButton.Name = "checkoutButton";
      checkoutButton.UseVisualStyleBackColor = true;
      // 
      // supportButton
      // 
      resources.ApplyResources(supportButton, "supportButton");
      supportButton.Name = "supportButton";
      supportButton.UseVisualStyleBackColor = true;
      // 
      // priceLabel
      // 
      resources.ApplyResources(priceLabel, "priceLabel");
      priceLabel.Name = "priceLabel";
      // 
      // languageLabel
      // 
      resources.ApplyResources(languageLabel, "languageLabel");
      languageLabel.Name = "languageLabel";
      // 
      // Form1
      // 
      resources.ApplyResources(this, "$this");
      AutoScaleMode = AutoScaleMode.Font;
      Controls.Add(languageLabel);
      Controls.Add(priceLabel);
      Controls.Add(supportButton);
      Controls.Add(checkoutButton);
      Controls.Add(cartButton);
      Controls.Add(signInButton);
      Controls.Add(welcomeLabel);
      Name = "Form1";
      Load += Form1_Load;
      ResumeLayout(false);
      PerformLayout();
    }

    #endregion

    private Label welcomeLabel;
    private Button signInButton;
    private Button cartButton;
    private Button checkoutButton;
    private Button supportButton;
    private Label priceLabel;
    private Label languageLabel;
  }
}

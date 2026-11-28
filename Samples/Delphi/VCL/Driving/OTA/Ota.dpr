program Ota;

{
  The Driving sample with over-the-air (OTA) translation updates from Soluling Cloud. It is the
  Multilingual sample - resource DLLs and a runtime language change - plus the NtOta unit, which
  downloads the changed resource DLLs that the project publishes in Soluling Cloud.

  Set SOLULING_PROJECT_GUID to the GUID of your Soluling Cloud project. Leave it empty to use only
  the resource DLLs next to the application, as the Multilingual sample does. See README.md.
}

uses
  NtInitialLocale,
  NtOta,
  Forms,
  Unit1 in 'Unit1.pas' {Form1};

{$R *.res}

const
  // The GUID of your project in Soluling Cloud, from the Overview tab of the project's Manage page.
  // Turn on Publish artifacts on its Integrations tab.
  SOLULING_PROJECT_GUID = 'cb1af00d-1cce-4d40-b124-e947c5c28ce2';

begin
  if SOLULING_PROJECT_GUID <> '' then
  begin
    // Use the resource DLLs downloaded before, and select the language again from both the
    // downloaded and the installed resource DLLs. Before the forms are created.
    TNtOta.Initialize(SOLULING_PROJECT_GUID);

    // Check for changed resource DLLs on every start, so you see a change at once when you try the
    // sample. Leave it out in your application: the default checks once a day.
    TNtOta.CheckInterval := 0;

    // Download the changed resource DLLs in the background. Called in the main thread when finished,
    // after the form has been created.
    TNtOta.UpdateAsync(
      procedure(status: TNtOtaStatus)
      begin
        if Form1 <> nil then
          Form1.OtaDone(status, False);
      end);
  end;

  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TForm1, Form1);
  Application.Run;
end.

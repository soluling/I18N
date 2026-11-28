program Ota;

{
  The FireMonkey Driving sample with over-the-air (OTA) translation updates from Soluling Cloud.
  It is the Localized sample - a multilingual resource embedded in the application - plus the
  NtResourceOta unit, which downloads the changed language files (.ntlang) that the project
  publishes in Soluling Cloud.

  Set SOLULING_PROJECT_GUID to the GUID of your Soluling Cloud project. Leave it empty to use only
  the translations embedded in the application, as the Localized sample does. See README.md.
}

{$R *.dres}

uses
  FMX.Forms,
  NtResourceOta,
  Unit1 in 'Unit1.pas' {Form1},
  FMX.NtLanguageDlg in '..\..\..\..\..\Library\Delphi\FMX.NtLanguageDlg.pas' {NtLanguageDialog};

{$R *.res}

const
  // The GUID of your project in Soluling Cloud, from the Overview tab of the project's Manage page.
  SOLULING_PROJECT_GUID = '4972b8c5-b5f7-42df-9172-6f9daa5cab64';

begin
  if SOLULING_PROJECT_GUID <> '' then
  begin
    // Use the language files downloaded before. Before the forms are created.
    TNtResourceOta.Initialize(SOLULING_PROJECT_GUID);

    // Check for changed language files on every start, so you see a change at once when you try
    // the sample. Leave it out in your application: the default checks once a day.
    TNtResourceOta.CheckInterval := 0;

    // Download the changed language files in the background. Called in the main thread when
    // finished, after the form has been created.
    TNtResourceOta.UpdateAsync(
      procedure(status: TNtResourceOtaStatus)
      begin
        if Form1 <> nil then
          Form1.OtaDone(status, False);
      end);
  end;

  Application.Initialize;
  Application.CreateForm(TForm1, Form1);
  Application.Run;
end.

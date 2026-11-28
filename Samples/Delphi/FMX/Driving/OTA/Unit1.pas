unit Unit1;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  FMX.Types, FMX.Controls, FMX.Forms, FMX.Dialogs, FMX.Objects, FMX.Edit,
  FMX.Menus, FMX.StdCtrls, FMX.Controls.Presentation, NtResourceOta;

type
  TForm1 = class(TForm)
    DistanceLabel: TLabel;
    DistanceEdit: TEdit;
    SpeedLabel: TLabel;
    SpeedEdit: TEdit;
    CalculateButton: TButton;
    CarImage: TImage;
    ResultLabel: TLabel;
    FlagImage: TImage;
    MainMenu1: TMainMenu;
    File1: TMenuItem;
    Calculate1: TMenuItem;
    N1: TMenuItem;
    Exit1: TMenuItem;
    Help1: TMenuItem;
    CheckTranslations1: TMenuItem;
    About1: TMenuItem;
    Language1: TMenuItem;
    procedure FormCreate(Sender: TObject);
    procedure Language1Click(Sender: TObject);
    procedure EditChange(Sender: TObject);
    procedure CalculateButtonClick(Sender: TObject);
    procedure Exit1Click(Sender: TObject);
    procedure CheckTranslations1Click(Sender: TObject);
    procedure About1Click(Sender: TObject);

  private
    function GetDistance: Double;
    function GetSpeed: Double;

  public
    // Tells the user the result of an OTA update. Shows a message when new translations were
    // downloaded, and when showAll is true, also when there was nothing new or the check failed.
    procedure OtaDone(status: TNtResourceOtaStatus; showAll: Boolean);

    property Distance: Double read GetDistance;
    property Speed: Double read GetSpeed;
  end;

var
  Form1: TForm1;

implementation

{$R *.fmx}

uses
  NtBase,
  NtPattern,
  NtResource,
  NtResourceString,
  FMX.NtImageTranslator,
  FMX.NtLanguageDlg,
  FMX.NtTranslator;

function TForm1.GetDistance: Double;
begin
  Result := StrToFloatDef(DistanceEdit.Text, 0);
end;

function TForm1.GetSpeed: Double;
begin
  Result := StrToFloatDef(SpeedEdit.Text, 0);
end;

procedure TForm1.FormCreate(Sender: TObject);
resourcestring
  SEnglish = 'English';
  SFinnish = 'Finnish';
  SGerman = 'German';
  SFrench = 'French';
  SSpanish = 'Spanish';
  SJapanese = 'Japanese';
begin
  NtResources.Add('English', 'English', SEnglish, 'en');
  NtResources.Add('Finnish', 'suomi', SFinnish, 'fi');
  NtResources.Add('German', 'Deutsch', SGerman, 'de');
  NtResources.Add('French', 'français', SFrench, 'fr');
  NtResources.Add('Spanish', 'español', SSpanish, 'es');
  NtResources.Add('Japanese', '日本語', SJapanese, 'ja');

  _T(Self);

  // Checking needs the project's GUID (Ota.dpr)
  CheckTranslations1.Visible := TNtResourceOta.ProjectGuid <> '';
  EditChange(Self);
end;

procedure TForm1.EditChange(Sender: TObject);
begin
  CalculateButton.Enabled := (Distance > 0) and (Speed > 0);
  Calculate1.Enabled := CalculateButton.Enabled;
end;

procedure TForm1.CalculateButtonClick(Sender: TObject);
resourcestring
  // This multi-plural pattern has two parameters (hours and minutes).
  // It uses standard plural rules of English (1 = singular, all other are plurals) plus special zero case in hours.
  SResultPlural = 'Driving time{plural, zero { } one { %d hour } other { %d hours }}{plural, one {%d minute} other {%d minutes}}.';
var
  time: Double;
  hours, minutes, totalMinutes: Integer;
begin
  if Speed = 0 then
    Exit;

  time := Distance/Speed;
  totalMinutes := Round(60*time);
  hours := totalMinutes div 60;
  minutes := totalMinutes mod 60;

  ResultLabel.Text := TMultiPattern.Format(SResultPlural, [hours, minutes]);
end;

procedure TForm1.Language1Click(Sender: TObject);
begin
  TNtLanguageDialog.Select(procedure
    begin
      CalculateButtonClick(Self);
    end);
end;

procedure TForm1.Exit1Click(Sender: TObject);
begin
  Close;
end;

procedure TForm1.CheckTranslations1Click(Sender: TObject);
begin
  // Check now, even if the last check was a moment ago
  TNtResourceOta.UpdateAsync(
    procedure(status: TNtResourceOtaStatus)
    begin
      OtaDone(status, True);
    end,
    True);
end;

procedure TForm1.OtaDone(status: TNtResourceOtaStatus; showAll: Boolean);
resourcestring
  SUpdated = 'New translations were downloaded: %s. They are used the next time you start the application.';
  SUpToDate = 'You have the newest translations.';
  SNotPublished = 'The Soluling Cloud project has no published files.';
  SFailed = 'Could not check for new translations: %s';
begin
  case status of
    rosUpdated:
      ShowMessage(Format(SUpdated, [TNtResourceOta.UpdatedLanguages.CommaText]));

    rosUpToDate, rosNotChecked:
      if showAll then
        ShowMessage(SUpToDate);

    rosNotPublished:
      if showAll then
        ShowMessage(SNotPublished);

    rosFailed:
      if showAll then
        ShowMessage(Format(SFailed, [TNtResourceOta.LastError]));
  end;
end;

procedure TForm1.About1Click(Sender: TObject);
resourcestring
  SAbout = 'Driving time calculator';
begin
  ShowMessage(SAbout);
end;

initialization
  DefaultLocale := 'fi';
end.

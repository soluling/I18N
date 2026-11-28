unit Unit1;

interface

uses
  Windows, Messages, SysUtils, Variants, Classes, Graphics, Controls, Forms,
  Dialogs, StdCtrls, ExtCtrls, ActnList, Menus, pngimage, Actions, NtOta;

type
  TForm1 = class(TForm)
    DistanceLabel: TLabel;
    DistanceEdit: TEdit;
    SpeedLabel: TLabel;
    SpeedEdit: TEdit;
    CalculateButton: TButton;
    CarImage: TImage;
    FlagImage: TImage;
    MainMenu1: TMainMenu;
    File1: TMenuItem;
    Calculate1: TMenuItem;
    Language1: TMenuItem;
    N1: TMenuItem;
    Exit1: TMenuItem;
    Help1: TMenuItem;
    CheckTranslations1: TMenuItem;
    About1: TMenuItem;
    ActionList1: TActionList;
    CalculateAction: TAction;
    ResultLabel: TLabel;
    procedure FormCreate(Sender: TObject);
    procedure EditChange(Sender: TObject);
    procedure CalculateActionExecute(Sender: TObject);
    procedure Language1Click(Sender: TObject);
    procedure Exit1Click(Sender: TObject);
    procedure CheckTranslations1Click(Sender: TObject);
    procedure About1Click(Sender: TObject);

  private
    function GetDistance: Double;
    function GetSpeed: Double;

  public
    // Tells the user the result of an OTA update. Shows a message when new translations were
    // downloaded, and when showAll is true, also when there was nothing new or the check failed.
    procedure OtaDone(status: TNtOtaStatus; showAll: Boolean);

    property Distance: Double read GetDistance;
    property Speed: Double read GetSpeed;
  end;

var
  Form1: TForm1;

implementation

{$R *.dfm}

uses
  NtBase, NtPattern, NtBaseTranslator, NtLanguageDlg, NtPictureTranslator;

function TForm1.GetDistance: Double;
begin
  Result := StrToFloatDef(DistanceEdit.Text, 0);
end;

function TForm1.GetSpeed: Double;
begin
  Result := StrToFloatDef(SpeedEdit.Text, 0);
end;

procedure TForm1.FormCreate(Sender: TObject);
begin
  // Checking needs the project's GUID (Ota.dpr)
  CheckTranslations1.Visible := TNtOta.ProjectGuid <> '';
  EditChange(Self);
end;

procedure TForm1.EditChange(Sender: TObject);
begin
  CalculateAction.Enabled := (Distance > 0) and (Speed > 0);
end;

procedure TForm1.CalculateActionExecute(Sender: TObject);
resourcestring
  // This multi-plular pattern has two parameters (hours and minutes).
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

  ResultLabel.Caption := TMultiPattern.Format(SResultPlural, [hours, minutes]);
end;

procedure TForm1.Language1Click(Sender: TObject);
begin
  // Show a language select dialog and turn on the selected language. The list has the languages
  // of the installed resource DLLs and of the downloaded ones, so a language added in Soluling
  // Cloud is in the list as soon as it has been downloaded.
  if TNtLanguageDialog.Select('en', 'English') then
  begin
    // Language has been changed.
    // Properties that were set on run time must be reset.
    CalculateActionExecute(Self);
  end;
end;

procedure TForm1.Exit1Click(Sender: TObject);
begin
  Close;
end;

procedure TForm1.CheckTranslations1Click(Sender: TObject);
begin
  // Check now, even if the last check was a moment ago
  TNtOta.UpdateAsync(
    procedure(status: TNtOtaStatus)
    begin
      OtaDone(status, True);
    end,
    True);
end;

procedure TForm1.OtaDone(status: TNtOtaStatus; showAll: Boolean);
resourcestring
  SUpdated = 'New translations were downloaded: %s. A new language is in the language list now. New translations of the language in use are used the next time you start the application.';
  SUpToDate = 'You have the newest translations.';
  SNotPublished = 'The Soluling Cloud project has no published files.';
  SFailed = 'Could not check for new translations: %s';
begin
  case status of
    osUpdated:
      ShowMessage(Format(SUpdated, [TNtOta.UpdatedLanguages.CommaText]));

    osUpToDate, osNotChecked:
      if showAll then
        ShowMessage(SUpToDate);

    osNotPublished:
      if showAll then
        ShowMessage(SNotPublished);

    osFailed:
      if showAll then
        ShowMessage(Format(SFailed, [TNtOta.LastError]));
  end;
end;

procedure TForm1.About1Click(Sender: TObject);
resourcestring
  SAbout = 'Driving time calculator';
begin
  ShowMessage(SAbout);
end;

initialization
  //NtEnabledProperties := STRING_TYPES;
end.

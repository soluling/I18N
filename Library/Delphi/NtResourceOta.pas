{
  @abstract Over-the-air (OTA) translation updates from Soluling Cloud for applications that
  use language files (.ntlang) or a multilingual resource (.ntres), such as FireMonkey
  applications, on every platform.

  Build the language files in Soluling (Delphi build options: language files, or both), and publish
  the project's localized files in Soluling Cloud. Then a translation fix or a new language reaches
  the users of the application the next time it starts, without a new release: the application
  downloads the changed .ntlang files in the background, keeps them in its own data folder, and
  uses them instead of its own translations. Without a connection, or before the first download,
  the application's own translations are used as before.

  Call Initialize in the project file before the forms are created, and then UpdateAsync:

  @longCode(#
uses
  NtResourceOta;

begin
  TNtResourceOta.Initialize('1b6e2f3a-...');  // The project's GUID, shown on its Manage page
  TNtResourceOta.UpdateAsync;
  Application.Initialize;
  ...
#)

  Initialize makes NtResources use the downloaded language files. UpdateAsync checks for changed
  files in a background thread and downloads them - once a day (CheckInterval), as translations
  change seldom; a failed check is tried again at the next start. Downloaded files are used from
  the next start: the translations of a running application don't change under it.

  A language file contains the forms of the application it was built for. A downloaded file is
  used only when it was built for the same version of the application as the application's own
  translations: Soluling writes the version of the Delphi project (FileVersion) to the files. Give
  the application a version number and update it when the forms change.

  The unit needs Delphi XE8 or later.
}
unit NtResourceOta;

{$I NtVer.inc}

interface

uses
  SysUtils, Classes;

const
  NT_RESOURCE_OTA_API_URL = 'https://www.soluling.com/api';        //< The default address of Soluling's API
  NT_RESOURCE_OTA_CDN_URL = 'https://www.soluling.com/artifacts';  //< The default address of the published files on Soluling's CDN

type
  { The result of an update check. }
  TNtResourceOtaStatus =
  (
    rosUpToDate,      //< The downloaded files are the newest ones.
    rosUpdated,       //< Changed files were downloaded. See TNtResourceOta.UpdatedLanguages.
    rosNotPublished,  //< The project has no published files, or there is no project with the GUID.
    rosFailed,        //< The check or a download failed. See TNtResourceOta.LastError.
    rosNotChecked     //< Not checked: the last check was less than TNtResourceOta.CheckInterval ago.
  );

  { Called when UpdateAsync is finished, in the main thread. }
  TNtResourceOtaDoneProc = reference to procedure(status: TNtResourceOtaStatus);

  { @abstract Downloads the changed language files of the application from Soluling Cloud. }
  TNtResourceOta = class
  private
    class var FProjectGuid: String;
    class var FApiUrl: String;
    class var FCdnUrl: String;
    class var FCheckInterval: Integer;
    class var FCacheDir: String;
    class var FLastError: String;
    class var FUpdatedLanguages: TStringList;

    class function GetDefaultCacheDir: String;
    class function GetIndexFileName: String;
    class procedure ApplyPendingFiles;
    class function CheckedRecently: Boolean;
    class procedure SaveLastCheck;
    class function Download(const url, fileName: String): Boolean;

  public
    class constructor Create;
    class destructor Destroy;

    { Makes NtResources use the downloaded language files: finishes the downloads that were waiting
      for the application to start again, and sets NtResources.UpdateDirectory. Call it in the
      project file before the forms are created.
      @param projectGuid  The GUID of the project in Soluling Cloud.
      @param apiUrl       The address of Soluling's API. Empty for the default.
      @param cacheDir     The folder of the downloaded files. Empty for a folder in the application's data. }
    class procedure Initialize(
      const projectGuid: String;
      const apiUrl: String = '';
      const cacheDir: String = '');

    { Checks for changed language files and downloads them, unless the last check was less than
      CheckInterval ago. Takes a moment, so call UpdateAsync from the main thread instead.
      @param force  Check even when the last check was less than CheckInterval ago.
      @return The result. }
    class function Update(force: Boolean = False): TNtResourceOtaStatus;

    { Runs Update in a background thread.
      @param onDone  Called with the result in the main thread when finished. Can be nil.
      @param force   Check even when the last check was less than CheckInterval ago. }
    class procedure UpdateAsync(onDone: TNtResourceOtaDoneProc = nil; force: Boolean = False);

    { Removes the downloaded files, so the application's own translations are used from the next start. }
    class procedure Clear;

    class property ProjectGuid: String read FProjectGuid;                  //< The GUID of the project.
    class property ApiUrl: String read FApiUrl;                            //< The address of Soluling's API.
    class property CdnUrl: String read FCdnUrl write FCdnUrl;              //< The address of the published files on Soluling's CDN, where the manifest is read first.
    class property CheckInterval: Integer read FCheckInterval write FCheckInterval;  //< Minutes between checks. Default 1440 (a day). 0 checks every time.
    class property CacheDir: String read FCacheDir;                        //< The folder of the downloaded files.
    class property LastError: String read FLastError;                      //< Why the last update failed.
    class property UpdatedLanguages: TStringList read FUpdatedLanguages;   //< The languages the last update downloaded.
  end;

implementation

{$IFNDEF DELPHIXE8}
  {$MESSAGE ERROR 'NtResourceOta needs Delphi XE8 or later'}
{$ENDIF}

uses
{$IFDEF MSWINDOWS}
  Windows,  // Inline RenameFile
{$ENDIF}
  IOUtils, DateUtils, System.JSON, System.Net.HttpClient, System.Net.URLClient, NtResource;

const
  LANGUAGE_FILE_EXT = '.ntlang';
  INDEX_FILE = 'ota.ini';           // File name = hash of each downloaded file; -hash for a rejected one
  PENDING_EXT = '.pending';         // A download waiting for the file it replaces to be free
  DOWNLOAD_EXT = '.download';       // A download in progress
  CLEAR_FILE = 'ota.clear';         // Clear couldn't remove all: Initialize removes them
  LAST_CHECK = '#LastCheck';        // The index's key of the last successful check, UTC (not a file name)
  DEFAULT_CHECK_INTERVAL = 24 * 60; // Translations change a few times a year: a check every start would only cost
  USER_AGENT = 'Soluling-OTA-Delphi-Resource/1.0';
  TIMEOUT = 15000;

class constructor TNtResourceOta.Create;
begin
  FUpdatedLanguages := TStringList.Create;
  FCdnUrl := NT_RESOURCE_OTA_CDN_URL;
  FCheckInterval := DEFAULT_CHECK_INTERVAL;
end;

class destructor TNtResourceOta.Destroy;
begin
  FUpdatedLanguages.Free;
end;

// A folder of the application's own data that the system keeps
class function TNtResourceOta.GetDefaultCacheDir: String;
var
  root, appName: String;
begin
  appName := TPath.GetFileNameWithoutExtension(ParamStr(0));

{$IF Defined(MSWINDOWS)}
  root := TPath.Combine(GetEnvironmentVariable('LOCALAPPDATA'), 'Soluling\Ota');
  root := TPath.Combine(root, appName);
{$ELSEIF Defined(ANDROID) or Defined(IOS)}
  // The application's private folder
  root := TPath.Combine(TPath.GetDocumentsPath, 'SolulingOta');
{$ELSEIF Defined(MACOS)}
  root := TPath.Combine(TPath.Combine(TPath.GetLibraryPath, 'Application Support/Soluling/Ota'), appName);
{$ELSE}
  root := TPath.Combine(TPath.Combine(TPath.GetHomePath, '.soluling/ota'), appName);
{$IFEND}

  Result := TPath.Combine(root, FProjectGuid);
end;

class function TNtResourceOta.GetIndexFileName: String;
begin
  Result := TPath.Combine(FCacheDir, INDEX_FILE);
end;

// Downloads that replace a file that was in use: the file is free now, before it's loaded
class procedure TNtResourceOta.ApplyPendingFiles;
var
  pending, target: String;
begin
  for pending in TDirectory.GetFiles(FCacheDir, '*' + PENDING_EXT) do
  begin
    target := ChangeFileExt(pending, '');

    if FileExists(target) then
      SysUtils.DeleteFile(target);

    if not RenameFile(pending, target) then
      SysUtils.DeleteFile(pending);
  end;

  for pending in TDirectory.GetFiles(FCacheDir, '*' + DOWNLOAD_EXT) do
    SysUtils.DeleteFile(pending);
end;

class procedure TNtResourceOta.Initialize(
  const projectGuid: String;
  const apiUrl: String;
  const cacheDir: String);
var
  fileName, languageId: String;
begin
  FProjectGuid := Trim(projectGuid);

  if apiUrl <> '' then
    FApiUrl := Trim(apiUrl)
  else
    FApiUrl := NT_RESOURCE_OTA_API_URL;

  while (FApiUrl <> '') and (FApiUrl[Length(FApiUrl)] = '/') do
    Delete(FApiUrl, Length(FApiUrl), 1);

  if cacheDir <> '' then
    FCacheDir := cacheDir
  else
    FCacheDir := GetDefaultCacheDir;

  try
    ForceDirectories(FCacheDir);

    // Clear couldn't remove a file in use: remove them all now, before they are loaded
    if FileExists(TPath.Combine(FCacheDir, CLEAR_FILE)) then
      for fileName in TDirectory.GetFiles(FCacheDir) do
        SysUtils.DeleteFile(fileName);

    ApplyPendingFiles;
  except
    // A folder that can't be written only means no updates - the application's own translations still work
  end;

  // Load the translations again with the downloaded files, keeping the selected language. Files
  // built for another version of the application are not used (TNtDelphiResources.UpdateDirectory).
  languageId := NtResources.LanguageId;
  NtResources.UpdateDirectory := FCacheDir;
  NtResources.Load;

  if languageId <> '' then
    NtResources.LanguageId := languageId;
end;

class function TNtResourceOta.Download(const url, fileName: String): Boolean;
var
  client: THTTPClient;
  stream: TFileStream;
  response: IHTTPResponse;
begin
  client := THTTPClient.Create;
  try
    client.UserAgent := USER_AGENT;
    client.ConnectionTimeout := TIMEOUT;
    client.ResponseTimeout := TIMEOUT;

    stream := TFileStream.Create(fileName, fmCreate);
    try
      response := client.Get(url, stream);
      Result := response.StatusCode = 200;

      if not Result then
        FLastError := Format('%s: %d %s', [url, response.StatusCode, response.StatusText]);
    finally
      stream.Free;
    end;
  finally
    client.Free;
  end;

  if not Result then
    SysUtils.DeleteFile(fileName);
end;

// Whether the last successful check was less than CheckInterval ago
class function TNtResourceOta.CheckedRecently: Boolean;
var
  index: TStringList;
  value: String;
  last: Int64;
begin
  Result := False;

  if (FCheckInterval <= 0) or not FileExists(GetIndexFileName) then
    Exit;

  index := TStringList.Create;
  try
    index.LoadFromFile(GetIndexFileName, TEncoding.UTF8);
    value := index.Values[LAST_CHECK];
  finally
    index.Free;
  end;

  if TryStrToInt64(value, last) then
    Result := (DateTimeToUnix(TTimeZone.Local.ToUniversalTime(Now)) - last) < Int64(FCheckInterval) * 60;
end;

class function TNtResourceOta.Update(force: Boolean): TNtResourceOtaStatus;
var
  client: THTTPClient;
  response: IHTTPResponse;
  manifest: TJSONValue;
  item: TJSONValue;
  index: TStringList;
  fileName, name, hash, url, language, known, temp, target, appVersion: String;
  failed: Boolean;
begin
  FUpdatedLanguages.Clear;
  FLastError := '';

  if (FProjectGuid = '') or (FCacheDir = '') then
  begin
    FLastError := 'Call TNtResourceOta.Initialize first';
    Exit(rosFailed);
  end;

  // The version that a downloaded file must have been built for. Without it no file would be used.
  appVersion := NtResources.LoadedAppVersion;

  if appVersion = '' then
  begin
    FLastError := 'The application''s translations have no version. Give the Delphi project a version number and build it in Soluling again, or set NtResources.AppVersion.';
    Exit(rosFailed);
  end;

  if not force and CheckedRecently then
    Exit(rosNotChecked);

  try
    client := THTTPClient.Create;
    try
      client.UserAgent := USER_AGENT;
      client.ConnectionTimeout := TIMEOUT;
      client.ResponseTimeout := TIMEOUT;

      // The static manifest on the CDN first: it costs nothing on Soluling's servers. The API's
      // when the CDN doesn't have one - a project not built since it started to be published there.
      response := nil;

      if FCdnUrl <> '' then
        response := client.Get(FCdnUrl + '/' + FProjectGuid + '/manifest.json');

      if (response = nil) or (response.StatusCode <> 200) then
        response := client.Get(FApiUrl + '/artifacts/' + FProjectGuid + '/manifest');
    finally
      client.Free;
    end;

    if response.StatusCode = 404 then
    begin
      SaveLastCheck;
      Exit(rosNotPublished);
    end;

    if response.StatusCode <> 200 then
    begin
      FLastError := Format('%d %s', [response.StatusCode, response.StatusText]);
      Exit(rosFailed);
    end;

    manifest := TJSONObject.ParseJSONValue(response.ContentAsString(TEncoding.UTF8));

    if not (manifest is TJSONArray) then
    begin
      manifest.Free;
      FLastError := 'The manifest is not valid';
      Exit(rosFailed);
    end;

    index := TStringList.Create;
    try
      if FileExists(GetIndexFileName) then
        index.LoadFromFile(GetIndexFileName, TEncoding.UTF8);

      failed := False;

      for item in TJSONArray(manifest) do
      begin
        if not item.TryGetValue<String>('fileName', fileName) or
          not item.TryGetValue<String>('hash', hash) or
          not item.TryGetValue<String>('url', url) then
        begin
          Continue;
        end;

        if not item.TryGetValue<String>('language', language) then
          language := '';

        // The published language files, such as fi.ntlang - not the other localized files
        name := ExtractFileName(StringReplace(fileName, '/', PathDelim, [rfReplaceAll]));

        if not SameText(ExtractFileExt(name), LANGUAGE_FILE_EXT) then
          Continue;

        known := index.Values[name];
        target := TPath.Combine(FCacheDir, name);

        // The same file as downloaded, or as rejected for another version of the application
        if ((known = hash) and (FileExists(target) or FileExists(target + PENDING_EXT))) or (known = '-' + hash) then
          Continue;

        temp := target + DOWNLOAD_EXT;

        if not Download(url, temp) then
        begin
          failed := True;
          Continue;
        end;

        // Built for another version of the application: its forms may differ
        if TNtDelphiResources.GetFileAppVersion(temp) <> appVersion then
        begin
          SysUtils.DeleteFile(temp);
          index.Values[name] := '-' + hash;
          Continue;
        end;

        // A file in use can't be replaced on Windows: it waits for the next start (ApplyPendingFiles)
        if FileExists(target) and not SysUtils.DeleteFile(target) then
        begin
          SysUtils.DeleteFile(target + PENDING_EXT);
          RenameFile(temp, target + PENDING_EXT);
        end
        else
          RenameFile(temp, target);

        index.Values[name] := hash;

        if language = '' then
          language := ChangeFileExt(name, '');

        FUpdatedLanguages.Add(language);
      end;

      // A check with a failed download is checked again next time
      if not failed then
        index.Values[LAST_CHECK] := IntToStr(DateTimeToUnix(TTimeZone.Local.ToUniversalTime(Now)));

      index.SaveToFile(GetIndexFileName, TEncoding.UTF8);
    finally
      index.Free;
      manifest.Free;
    end;

    if FUpdatedLanguages.Count > 0 then
      Result := rosUpdated
    else if failed then
      Result := rosFailed
    else
      Result := rosUpToDate;
  except
    on e: Exception do
    begin
      FLastError := e.Message;
      Result := rosFailed;
    end;
  end;
end;

// Records a successful check without downloads (no published files)
class procedure TNtResourceOta.SaveLastCheck;
var
  index: TStringList;
begin
  index := TStringList.Create;
  try
    try
      if FileExists(GetIndexFileName) then
        index.LoadFromFile(GetIndexFileName, TEncoding.UTF8);

      index.Values[LAST_CHECK] := IntToStr(DateTimeToUnix(TTimeZone.Local.ToUniversalTime(Now)));
      index.SaveToFile(GetIndexFileName, TEncoding.UTF8);
    except
      // Not saved: checked again next time
    end;
  finally
    index.Free;
  end;
end;

class procedure TNtResourceOta.UpdateAsync(onDone: TNtResourceOtaDoneProc; force: Boolean);
begin
  TThread.CreateAnonymousThread(
    procedure
    var
      status: TNtResourceOtaStatus;
    begin
      status := Update(force);

      if Assigned(onDone) then
        TThread.Queue(nil,
          procedure
          begin
            onDone(status);
          end);
    end).Start;
end;

class procedure TNtResourceOta.Clear;
var
  fileName: String;
  inUse: Boolean;
begin
  if (FCacheDir = '') or not TDirectory.Exists(FCacheDir) then
    Exit;

  inUse := False;

  for fileName in TDirectory.GetFiles(FCacheDir) do
    if not SysUtils.DeleteFile(fileName) then
      inUse := True;

  // A file in use is removed at the next start, before it's loaded - see Initialize
  if inUse then
    TFile.WriteAllText(TPath.Combine(FCacheDir, CLEAR_FILE), '');
end;

end.

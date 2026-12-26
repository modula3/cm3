#if !Defined(AppVersion) || !Defined(ReleaseTag) || !Defined(SourceCommit) || !Defined(StageDir) || !Defined(OutputDir)
  #error Pass AppVersion, ReleaseTag, SourceCommit, StageDir, and OutputDir to ISCC.
#endif

[Setup]
AppId=CM3.AMD64_NT
AppName=Critical Mass Modula-3 (64-bit)
AppVersion={#AppVersion}
AppVerName=CM3 {#ReleaseTag} (AMD64_NT)
AppPublisher=CM3 project
AppPublisherURL=https://github.com/modula3/cm3
AppSupportURL=https://github.com/modula3/cm3/issues
DefaultDirName={sd}\cm3
DefaultGroupName=CM3
OutputDir={#OutputDir}
OutputBaseFilename=cm3-{#ReleaseTag}-AMD64_NT-setup
SetupArchitecture=x64
ArchitecturesAllowed=x64os
MinVersion=10.0
PrivilegesRequired=admin
PrivilegesRequiredOverridesAllowed=commandline
ChangesEnvironment=yes
Compression=lzma2
SolidCompression=yes
WizardStyle=modern
UninstallDisplayName=Critical Mass Modula-3 {#ReleaseTag} (64-bit)
VersionInfoVersion={#AppVersion}.0
VersionInfoDescription=CM3 AMD64_NT installer from commit {#SourceCommit}

[Tasks]
Name: "addpath"; Description: "Add CM3 to PATH"; GroupDescription: "Command prompt options:"
Name: "buildtools"; Description: "Install Microsoft C++ Build Tools and Windows SDK if missing (internet required)"; GroupDescription: "Development prerequisites:"

[Files]
Source: "install-prerequisites.ps1"; Flags: dontcopy noencryption
Source: "install-directory-acl.ps1"; Flags: dontcopy noencryption
Source: "{#StageDir}\vc_redist.x64.exe"; Flags: dontcopy noencryption
Source: "{#StageDir}\cm3\*"; DestDir: "{app}"; Flags: recursesubdirs createallsubdirs ignoreversion
Source: "cm3-dev.bat"; DestDir: "{app}"; Flags: ignoreversion
Source: "README.txt"; DestDir: "{app}"; Flags: ignoreversion

[Registry]
Root: HKLM; Subkey: "Software\CM3\AMD64_NT"; ValueType: string; ValueName: "ProtectedInstallDir"; ValueData: "{app}"; Flags: uninsdeletevalue; Check: IsAdminInstallMode

[Icons]
Name: "{group}\CM3 x64 Developer Command Prompt"; Filename: "{app}\cm3-dev.bat"; WorkingDir: "{app}"; Comment: "CM3 and the x64 Visual C++ build environment"
Name: "{group}\CM3 Readme"; Filename: "{app}\README.txt"

[Code]
const
  EnvironmentMessage = $001A;
  AbortIfHung = 2;
  PathMarkerKey = 'Software\CM3\AMD64_NT';
  PathMarkerName = 'AddedPath';
  ProtectedDirectoryName = 'ProtectedInstallDir';
  UninstallKey = 'Software\Microsoft\Windows\CurrentVersion\Uninstall\CM3.AMD64_NT_is1';

function SendTextMessageTimeout(hWnd: HWND; Msg: UINT; wParam: UINT_PTR;
  lParam: PAnsiChar; fuFlags: UINT; uTimeout: UINT;
  out lpdwResult: DWORD): LRESULT;
  external 'SendMessageTimeoutA@user32.dll stdcall';

procedure RefreshEnvironment;
var
  MessageText: AnsiString;
  MessageResult: DWORD;
begin
  MessageText := 'Environment';
  SendTextMessageTimeout(HWND_BROADCAST, EnvironmentMessage, 0,
    PAnsiChar(MessageText), AbortIfHung, 5000, MessageResult);
end;

function PathRegistryRoot: Integer;
begin
  if IsAdminInstallMode then
    Result := HKEY_LOCAL_MACHINE
  else
    Result := HKEY_CURRENT_USER;
end;

function PathRegistryKey: String;
begin
  if IsAdminInstallMode then
    Result := 'SYSTEM\CurrentControlSet\Control\Session Manager\Environment'
  else
    Result := 'Environment';
end;

function OtherInstallRoot: Integer;
begin
  if IsAdminInstallMode then
    Result := HKEY_CURRENT_USER
  else
    Result := HKEY_LOCAL_MACHINE;
end;

function SameDirectory(const First, Second: String): Boolean;
begin
  Result := CompareText(AddBackslash(ExpandFileName(First)),
    AddBackslash(ExpandFileName(Second))) = 0;
end;

function DirectoryHasEntries(const Directory: String): Boolean;
var
  Entry: TFindRec;
begin
  Result := False;
  if not DirExists(Directory) then
    Exit;

  if FindFirst(AddBackslash(Directory) + '*', Entry) then
  begin
    try
      repeat
        if (Entry.Name <> '.') and (Entry.Name <> '..') then
        begin
          Result := True;
          Exit;
        end;
      until not FindNext(Entry);
    finally
      FindClose(Entry);
    end;
  end;
end;

procedure ClearPathMarker;
begin
  RegDeleteValue(PathRegistryRoot, PathMarkerKey, PathMarkerName);
  RegDeleteKeyIfEmpty(PathRegistryRoot, PathMarkerKey);
end;

procedure AddCm3ToPath;
var
  CurrentPath: String;
  Cm3Bin: String;
begin
  Cm3Bin := ExpandConstant('{app}\bin');
  if not RegQueryStringValue(PathRegistryRoot, PathRegistryKey, 'Path', CurrentPath) then
    CurrentPath := '';

  if Pos(';' + Lowercase(Cm3Bin) + ';', ';' + Lowercase(CurrentPath) + ';') > 0 then
    Exit;

  if CurrentPath = '' then
    CurrentPath := Cm3Bin
  else if CurrentPath[Length(CurrentPath)] = ';' then
    CurrentPath := CurrentPath + Cm3Bin
  else
    CurrentPath := CurrentPath + ';' + Cm3Bin;

  if RegWriteExpandStringValue(PathRegistryRoot, PathRegistryKey, 'Path', CurrentPath) then
  begin
    RegWriteStringValue(PathRegistryRoot, PathMarkerKey, PathMarkerName, Cm3Bin);
    RefreshEnvironment;
  end
  else
    MsgBox('CM3 was installed, but Setup could not add it to PATH.', mbError, MB_OK);
end;

procedure RemoveCm3FromPath;
var
  CurrentPath: String;
  WrappedPath: String;
  Cm3Bin: String;
  AddedPath: String;
begin
  Cm3Bin := ExpandConstant('{app}\bin');
  if not RegQueryStringValue(PathRegistryRoot, PathMarkerKey, PathMarkerName, AddedPath) then
    Exit;
  if CompareText(AddedPath, Cm3Bin) <> 0 then
    Exit;
  if not RegQueryStringValue(PathRegistryRoot, PathRegistryKey, 'Path', CurrentPath) then
  begin
    ClearPathMarker;
    Exit;
  end;

  WrappedPath := ';' + CurrentPath + ';';
  { SupportDBCS is true here. The exact PATH text written by Setup is removed. }
  if StringChangeEx(WrappedPath, ';' + Cm3Bin + ';', ';', True) = 0 then
  begin
    ClearPathMarker;
    Exit;
  end;

  Delete(WrappedPath, 1, 1);
  Delete(WrappedPath, Length(WrappedPath), 1);
  if RegWriteExpandStringValue(PathRegistryRoot, PathRegistryKey, 'Path', WrappedPath) then
  begin
    ClearPathMarker;
    RefreshEnvironment
  end
  else
    MsgBox('CM3 was removed, but Uninstall could not update PATH.', mbError, MB_OK);
end;

function CheckDirectoryPermissions(const Action, Directory: String): Boolean;
var
  PowerShell: String;
  Parameters: String;
  ResultCode: Integer;
  Output: TExecOutput;
  OutputIndex: Integer;
begin
  PowerShell := ExpandConstant('{sys}\WindowsPowerShell\v1.0\powershell.exe');
  Parameters := '-NoProfile -ExecutionPolicy Bypass -File "' +
    ExpandConstant('{tmp}\install-directory-acl.ps1') + '" -Action ' + Action +
    ' -Directory "' + Directory + '"';
  Result := ExecAndCaptureOutput(PowerShell, Parameters, '', SW_SHOWNORMAL,
    ewWaitUntilTerminated, ResultCode, Output);
  if Result then
  begin
    for OutputIndex := 0 to GetArrayLength(Output.StdOut) - 1 do
      Log('Directory permissions: ' + Output.StdOut[OutputIndex]);
    for OutputIndex := 0 to GetArrayLength(Output.StdErr) - 1 do
      Log('Directory permissions error: ' + Output.StdErr[OutputIndex]);
    Result := ResultCode = 0;
  end;
end;

function PrepareToInstall(var NeedsRestart: Boolean): String;
var
  TargetDir: String;
  PreviousDir: String;
  OtherDir: String;
  UninstallCommand: String;
  Uninstaller: String;
  HasPrevious: Boolean;
  Retry: Integer;
  PowerShell: String;
  Parameters: String;
  ResultCode: Integer;
  Output: TExecOutput;
  OutputIndex: Integer;
  ProtectedDir: String;
begin
  Result := '';
  TargetDir := ExpandConstant('{app}');
  HasPrevious := RegKeyExists(PathRegistryRoot, UninstallKey);

  if HasPrevious then
  begin
    if not RegQueryStringValue(PathRegistryRoot, UninstallKey,
      'Inno Setup: App Path', PreviousDir) or
      not RegQueryStringValue(PathRegistryRoot, UninstallKey,
      'UninstallString', UninstallCommand) then
    begin
      Result := 'The existing CM3 installer record is incomplete. Remove that installation before continuing.';
      Exit;
    end;

    Uninstaller := RemoveQuotes(UninstallCommand);
    if not SameDirectory(ExtractFileDir(Uninstaller), PreviousDir) or
      not WildcardMatch(Lowercase(ExtractFileName(Uninstaller)), 'unins*.exe') or
      not FileExists(Uninstaller) then
    begin
      Result := 'The existing CM3 uninstaller could not be verified. Remove that installation before continuing.';
      Exit;
    end;
  end;

  if RegKeyExists(OtherInstallRoot, UninstallKey) then
  begin
    if not RegQueryStringValue(OtherInstallRoot, UninstallKey,
      'Inno Setup: App Path', OtherDir) then
    begin
      Result := 'Another CM3 installer record is incomplete. Remove that installation before continuing.';
      Exit;
    end;
    if SameDirectory(TargetDir, OtherDir) then
    begin
      Result := 'This folder belongs to a CM3 installation in the other install mode. Choose another folder.';
      Exit;
    end;
  end;

  if DirectoryHasEntries(TargetDir) and
    (not HasPrevious or not SameDirectory(TargetDir, PreviousDir)) then
  begin
    Result := 'This folder already contains files that this installer does not own. Choose an empty folder.';
    Exit;
  end;

  ExtractTemporaryFile('install-directory-acl.ps1');
  if HasPrevious and IsAdminInstallMode then
  begin
    if not RegQueryStringValue(HKEY_LOCAL_MACHINE, PathMarkerKey,
      ProtectedDirectoryName, ProtectedDir) or
      not SameDirectory(ProtectedDir, PreviousDir) then
    begin
      Result := 'The previous all-users CM3 installation has no protected directory record. ' +
        'Remove it manually before running Setup again.';
      Exit;
    end;
    if not CheckDirectoryPermissions('Verify', PreviousDir) then
    begin
      Result := 'The previous all-users CM3 directory is not protected. ' +
        'Remove that installation manually before running Setup again.';
      Exit;
    end;
  end;

  ExtractTemporaryFile('install-prerequisites.ps1');
  ExtractTemporaryFile('vc_redist.x64.exe');

  PowerShell := ExpandConstant('{sys}\WindowsPowerShell\v1.0\powershell.exe');
  Parameters := '-NoProfile -ExecutionPolicy Bypass -File "' +
    ExpandConstant('{tmp}\install-prerequisites.ps1') + '" -VCRedistPath "' +
    ExpandConstant('{tmp}\vc_redist.x64.exe') + '"';
  if WizardIsTaskSelected('buildtools') then
    Parameters := Parameters + ' -InstallBuildTools';

  if not ExecAndCaptureOutput(PowerShell, Parameters, '', SW_SHOWNORMAL,
    ewWaitUntilTerminated, ResultCode, Output) then
  begin
    Result := 'Setup could not start the prerequisite check.';
    Exit;
  end;

  for OutputIndex := 0 to GetArrayLength(Output.StdOut) - 1 do
    Log('Prerequisites: ' + Output.StdOut[OutputIndex]);
  for OutputIndex := 0 to GetArrayLength(Output.StdErr) - 1 do
    Log('Prerequisites error: ' + Output.StdErr[OutputIndex]);

  if ResultCode = 3010 then
  begin
    NeedsRestart := True;
    Result := 'A restart is needed to finish installing Visual C++ prerequisites. ' +
      'Restart Windows, then run CM3 Setup again.';
  end
  else if ResultCode <> 0 then
    Result := 'A Visual C++ prerequisite could not be installed. ' +
      'See the Setup log for details. Exit code: ' + IntToStr(ResultCode) + '.';

  if Result <> '' then
    Exit;

  if HasPrevious then
  begin
    if not Exec(Uninstaller, '/VERYSILENT /SUPPRESSMSGBOXES /NORESTART', '',
      SW_HIDE, ewWaitUntilTerminated, ResultCode) or (ResultCode <> 0) then
    begin
      Result := 'The previous CM3 installation could not be removed. Setup stopped before copying new files.';
      Exit;
    end;

    for Retry := 1 to 50 do
    begin
      if not RegKeyExists(PathRegistryRoot, UninstallKey) then
        Break;
      Sleep(200);
    end;
    if RegKeyExists(PathRegistryRoot, UninstallKey) then
    begin
      Result := 'The previous CM3 uninstall did not finish. Run Setup again after it completes.';
      Exit;
    end;

    if SameDirectory(TargetDir, PreviousDir) and
      (FileExists(AddBackslash(TargetDir) + 'bin\cm3.exe') or
        FileExists(AddBackslash(TargetDir) + 'bin\cm3.cfg') or
        DirectoryHasEntries(AddBackslash(TargetDir) + 'pkg')) then
    begin
      Result := 'The previous CM3 installation was removed, but files remain at ' +
        TargetDir + '. Move the remaining CM3 files out before running Setup again.';
      Exit;
    end;
  end;

  if IsAdminInstallMode and
    HasPrevious and SameDirectory(TargetDir, PreviousDir) and
    DirExists(TargetDir) and
    not CheckDirectoryPermissions('Verify', TargetDir) then
  begin
    Result := 'The previous CM3 installation was removed, but the remaining directory ' +
      'is not protected: ' + TargetDir + '. Move its files out before running Setup again.';
    Exit;
  end;

  if IsAdminInstallMode then
  begin
    if not CheckDirectoryPermissions('Protect', TargetDir) then
    begin
      Result := 'Setup could not protect the all-users CM3 directory at ' +
        TargetDir + '. See the Setup log for details.';
      Exit;
    end;
    if (not HasPrevious or not SameDirectory(TargetDir, PreviousDir)) and
      DirectoryHasEntries(TargetDir) then
      Result := 'This folder already contains files that this installer does not own. Choose an empty folder.';
  end;
end;

procedure CurStepChanged(CurStep: TSetupStep);
begin
  if (CurStep = ssPostInstall) and WizardIsTaskSelected('addpath') then
    AddCm3ToPath;
end;

procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep);
begin
  if CurUninstallStep = usUninstall then
    RemoveCm3FromPath;
end;

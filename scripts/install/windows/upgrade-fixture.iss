#if !Defined(FixtureFile) || !Defined(OutputDir)
  #error Pass FixtureFile and OutputDir to ISCC.
#endif

[Setup]
AppId=CM3.AMD64_NT
AppName=Critical Mass Modula-3 (64-bit)
AppVersion=0.0.1
DefaultDirName={sd}\cm3
OutputDir={#OutputDir}
OutputBaseFilename=cm3-upgrade-fixture
SetupArchitecture=x64
ArchitecturesAllowed=x64os
PrivilegesRequired=admin
PrivilegesRequiredOverridesAllowed=commandline

[Files]
Source: "install-directory-acl.ps1"; Flags: dontcopy noencryption
Source: "{#FixtureFile}"; DestDir: "{app}\pkg"; DestName: "obsolete-package.txt"

[Registry]
Root: HKLM; Subkey: "Software\CM3\AMD64_NT"; ValueType: string; ValueName: "ProtectedInstallDir"; ValueData: "{app}"; Flags: uninsdeletevalue; Check: IsAdminInstallMode

[Code]
procedure CurStepChanged(CurStep: TSetupStep);
var
  PowerShell: String;
  Parameters: String;
  ResultCode: Integer;
begin
  if (CurStep <> ssInstall) or not IsAdminInstallMode then
    Exit;

  ExtractTemporaryFile('install-directory-acl.ps1');
  PowerShell := ExpandConstant('{sys}\WindowsPowerShell\v1.0\powershell.exe');
  Parameters := '-NoProfile -ExecutionPolicy Bypass -File "' +
    ExpandConstant('{tmp}\install-directory-acl.ps1') +
    '" -Action Protect -Directory "' + ExpandConstant('{app}') + '"';
  if not Exec(PowerShell, Parameters, '', SW_HIDE, ewWaitUntilTerminated,
    ResultCode) or (ResultCode <> 0) then
    RaiseException('Could not protect the fixture installation directory.');
end;

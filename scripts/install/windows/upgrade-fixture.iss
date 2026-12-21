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
Source: "{#FixtureFile}"; DestDir: "{app}\pkg"; DestName: "obsolete-package.txt"

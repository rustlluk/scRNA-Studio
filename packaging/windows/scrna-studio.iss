#ifndef AppVersion
  #define AppVersion "0.1.0"
#endif

[Setup]
AppId={{09B20837-9697-4A29-B904-BCD6AF024019}
AppName=scRNA Studio
AppVersion={#AppVersion}
DefaultDirName={localappdata}\Programs\scRNA Studio
DefaultGroupName=scRNA Studio
DisableProgramGroupPage=yes
PrivilegesRequired=lowest
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
OutputDir={#OutputFolder}
OutputBaseFilename=scrna-studio-{#AppVersion}-windows-x64
SetupIconFile=scrna-studio.ico
UninstallDisplayIcon={app}\scrna-studio.ico
Compression=lzma2
SolidCompression=yes

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"

[Files]
Source: "{#Payload}\*"; DestDir: "{app}"; Flags: ignoreversion recursesubdirs createallsubdirs

[Icons]
Name: "{autoprograms}\scRNA Studio"; Filename: "{cmd}"; Parameters: "/d /c ""{app}\launch.cmd"""; WorkingDir: "{app}"; IconFilename: "{app}\scrna-studio.ico"; Flags: runminimized
Name: "{autodesktop}\scRNA Studio"; Filename: "{cmd}"; Parameters: "/d /c ""{app}\launch.cmd"""; WorkingDir: "{app}"; IconFilename: "{app}\scrna-studio.ico"; Flags: runminimized; Tasks: desktopicon

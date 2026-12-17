#ifndef AppVersion
  #define AppVersion "0.2.0"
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
Name: "{autoprograms}\scRNA Studio"; Filename: "{app}\electron\electron.exe"; Parameters: """{app}\app\desktop"""; WorkingDir: "{app}"; IconFilename: "{app}\scrna-studio.ico"
Name: "{autodesktop}\scRNA Studio"; Filename: "{app}\electron\electron.exe"; Parameters: """{app}\app\desktop"""; WorkingDir: "{app}"; IconFilename: "{app}\scrna-studio.ico"; Tasks: desktopicon
Name: "{autoprograms}\scRNA Studio (Browser)"; Filename: "{cmd}"; Parameters: "/d /s /c """"{app}\launch.cmd"" --browser"""; WorkingDir: "{app}"; IconFilename: "{app}\scrna-studio.ico"; Flags: runminimized

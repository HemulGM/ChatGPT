unit ChatGPT.Functions;

interface

uses
  {$IFDEF MSWINDOWS}
  Winapi.Windows,
  {$ENDIF}
  System.SysUtils, OpenAI.Chat.Functions,
  ChatGPT.Functions.external, ChatGPT.Functions.external.Intf;

const
  LibExtMask = {$IFDEF MSWINDOWS}     '*.dll'; {$ENDIF}
               {$IFDEF LINUX}         '*.so';  {$ENDIF}
               {$IF DEFINED(MACOS) OR
                    DEFINED(IOS) OR
                    DEFINED(IOS64)}   '*.o';   {$ENDIF}
               {$IFDEF ANDROID}       '*.so';  {$ENDIF}

type
  TGPTFunctionsFunc = function: TArray<IChatFunctionExternal>;

function LoadExternalFunctions(const AllowListFile: string): TArray<IChatFunction>;

implementation

uses
  System.IOUtils;

{$IFDEF MSWINDOWS}
const
  SearchDllLoadDir = $00000100;
  SearchDefaultDirs = $00001000;
{$ENDIF}

function LoadExternalFunctions(const AllowListFile: string): TArray<IChatFunction>;
begin
  if not TFile.Exists(AllowListFile) then
    Exit(nil);

  for var Line in TFile.ReadAllLines(AllowListFile, TEncoding.UTF8) do
  begin
    var Path := Line.Trim;
    if Path.IsEmpty or Path.StartsWith('#') or not TPath.IsPathRooted(Path) then
      Continue;
    Path := TPath.GetFullPath(Path);
    if not SameText(TPath.GetExtension(Path), LibExtMask.Substring(1)) or not TFile.Exists(Path) then
      Continue;

    {$IFDEF MSWINDOWS}
    // Absolute allowlisted library path, with dependencies resolved from its directory and system paths.
    var Handle := LoadLibraryEx(PChar(Path), 0, SearchDllLoadDir or SearchDefaultDirs);
    {$ELSE}
    var Handle := LoadLibrary(PChar(Path));
    {$ENDIF}
    if Handle = 0 then
      Continue;
    try
      try
        var Factory: TGPTFunctionsFunc := GetProcAddress(Handle, 'gptfunctions');
        if not Assigned(Factory) then
          Continue;
        var Items: TArray<IChatFunction>;
         try
          for var Item in Factory() do
            if Item <> nil then
              Items := Items + [TChatFunctionExternal.Create(Item)];
          Result := Result + Items;
          // Keep the module mapped until process exit for returned interfaces.
          Handle := 0;
        finally
          Items := nil;
         end;
      except
        // Reject this library and continue with the remaining approved plugins.
      end;
    finally
      if Handle <> 0 then
        FreeLibrary(Handle);
    end;
  end;
end;

end.

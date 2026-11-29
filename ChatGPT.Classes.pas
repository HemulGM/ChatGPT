unit ChatGPT.Classes;

interface

uses
  System.SysUtils, OpenAI.Chat.Functions;

{$SCOPEDENUMS ON}

type
  TWindowMode = (Compact, Full);

  TPartType = (Text, Code);

  TMessageKind = (User, Assistant, System, Error, Func);

  TMessageKindHelper = record helper for TMessageKind
    function ToString: string;
    class function FromString(const Value: string): TMessageKind; static;
  end;

  TMessageFuncState = (Wait, Success, Error, Executing);

  TPart = record
    PartType: TPartType;
    Content: string;
    Language: string;
  end;

  TUnderMouse = record
    WordStart: Int64;
    WordLength: Int64;
    WordLine: Int64;
    Text: string;
  end;

  TOnFuncExecute = procedure(Sender: TObject; const FuncName, FuncArgs: string; Callback: TProc<Boolean, string>) of object;

  TOnNeedFuncList = procedure(Sender: TObject; out Items: TArray<IChatFunction>) of object;

  TOnTextUpdated = procedure(Sender: TObject; const MessageId, Text: string) of object;

const
  MaxMessageWidth = 850;

procedure OpenUrl(const URL: string);

implementation

uses
  {$IFDEF ANDROID}
  Androidapi.Helpers, Androidapi.JNI.GraphicsContentViewText, Androidapi.JNI.NET,
  {$ENDIF}
  {$IF DEFINED(IOS) OR DEFINED(IOS64)}
  MacApi.Helpers, iOSApi.Foundation, FMX.Helpers.iOS,
  {$ENDIF}
  {$IFDEF LINUX}
  Posix.Stdlib,
  {$ENDIF}
  {$IF Defined(MACOS) and not Defined(IOS)}
  Macapi.AppKit, Macapi.Helpers,
  {$ENDIF}
  {$IFDEF MSWINDOWS}
  ShellAPI, DarkModeApi.FMX, FMX.Platform.Win,
  {$ENDIF}
  FMX.Platform;

procedure OpenUrl(const URL: string);
begin
  {$IF Defined(ANDROID)}
  TAndroidHelper.Context.startActivity(TJIntent.JavaClass.init(TJIntent.JavaClass.ACTION_VIEW, StrToJURI(URL)));
  {$ELSEIF Defined(IOS) or Defined(IOS64)}
  SharedApplication.OpenURL(StrToNSUrl(URL));
  {$ELSEIF Defined(MACOS)}
  TNSWorkspace.Wrap(TNSWorkspace.OCClass.sharedWorkspace).openURL(StrToNSUrl(URL));
  {$ELSEIF Defined(LINUX)}
  // Keep the URL a single shell argument, including any apostrophes.
  var QuotedURL := #39 + URL.Replace(#39, #39#34#39#34#39) + #39;
  _system(PAnsiChar(UTF8String('xdg-open ' + QuotedURL)));
  {$ELSEIF Defined(MSWINDOWS)}
  ShellExecute(0, 'open', PChar(URL), nil, nil, 1);
  {$ENDIF}
end;

{ TMessageKindHelper }

class function TMessageKindHelper.FromString(const Value: string): TMessageKind;
begin
  if Value = 'system' then
    Exit(TMessageKind.System)
  else if Value = 'user' then
    Exit(TMessageKind.User)
  else if Value = 'assistant' then
    Exit(TMessageKind.Assistant)
  else if Value = 'error' then
    Exit(TMessageKind.Error)
  else if Value = 'function' then
    Exit(TMessageKind.Func)
  else
    Result := TMessageKind.User;
end;

function TMessageKindHelper.ToString: string;
begin
  case Self of
    TMessageKind.System:
      Result := 'system';
    TMessageKind.User:
      Result := 'user';
    TMessageKind.Assistant:
      Result := 'assistant';
    TMessageKind.Error:
      Result := 'error';
    TMessageKind.Func:
      Result := 'function';
  end;
end;

end.


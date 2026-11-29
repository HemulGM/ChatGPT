unit ChatGPT.FrameChat;

interface

{$IF DEFINED(ANDROID) OR DEFINED(IOS) OR DEFINED(IOS64)}
  {$DEFINE MOBILE}
{$ENDIF}

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  FMX.Types, FMX.Graphics, FMX.Controls, FMX.Forms, FMX.Dialogs, FMX.StdCtrls,
  FMX.Objects, FMX.Layouts, FMX.Memo.Types, FMX.Controls.Presentation,
  FMX.Memo.Style, FMX.ScrollBox, FMX.Memo, OpenAI, OpenAI.Completions,
  FMX.Edit.Style, ChatGPT.FrameMessage, ChatGPT.Classes, System.Threading,
  FMX.Edit, FMX.ImgList, OpenAI.Chat, System.Generics.Collections, OpenAI.Audio,
  OpenAI.Utils.ChatHistory, OpenAI.Images, ChatGPT.ChatSettings, System.JSON,
  FMX.Effects, FMX.ListBox, System.Skia, FMX.Skia, ChatGPT.SoundRecorder,
  FMX.InertialMovement, System.RTLConsts, OpenAI.Chat.Functions,
  ChatGPT.Attachments;

type
  TButton = class(FMX.StdCtrls.TButton)
  public
    procedure SetBounds(X, Y, AWidth, AHeight: Single); override;
  end;

  TLabel = class(FMX.StdCtrls.TLabel)
  public
    procedure SetBounds(X, Y, AWidth, AHeight: Single); override;
  end;

  TFixedScrollCalculations = class(TScrollCalculations)
  protected
    procedure DoChanged; override;
  end;

  TVertScrollBox = class(FMX.Layouts.TVertScrollBox)
  private
    FViewPositionY: Single;
    procedure SetViewPositionY(const Value: Single);
  protected
    function CreateAniCalculations: TScrollCalculations; override;
  published
    property ViewPositionY: Single read FViewPositionY write SetViewPositionY;
  end;

  TMemo = class(FMX.Memo.TMemo)
  private
    FViewPos: Single;
    procedure SetViewPos(const Value: Single);
  public
    property ViewPos: Single read FViewPos write SetViewPos;
  end;

  TChatLifetime = class(TInterfacedObject)
    Active: Boolean;
  end;

  IChatStreamText = interface
    procedure Append(const Delta: string);
    function Take: string;
  end;

  TPendingChatCall = record
    Call: TChatToolCallBuild;
    ResultText: string;
    Resolved: Boolean;
  end;

  TFrameChat = class(TFrame)
    VertScrollBoxChat: TVertScrollBox;
    LayoutSend: TLayout;
    RectangleSendBG: TRectangle;
    MemoQuery: TMemo;
    LayoutQuery: TLayout;
    RectangleMemoBG: TRectangle;
    LayoutSendControls: TLayout;
    LayoutTyping: TLayout;
    TimerTyping: TTimer;
    TimerStream: TTimer;
    LayoutTypingContent: TLayout;
    Layout3: TLayout;
    RectangleBot: TRectangle;
    Path3: TPath;
    Layout4: TLayout;
    RectangleIndicate: TRectangle;
    LabelTyping: TLabel;
    LineBorder: TLine;
    LayoutWelcome: TLayout;
    RectangleBG: TRectangle;
    LabelWelcomeTitle: TLabel;
    FlowLayoutWelcome: TFlowLayout;
    LayoutExampleTitle: TLayout;
    PathExaFull: TPath;
    ButtonExample3: TButton;
    ButtonExample2: TButton;
    ButtonExample1: TButton;
    LayoutCapabilitiesTitle: TLayout;
    PathCapFull: TPath;
    Label5: TLabel;
    Label6: TLabel;
    Label9: TLabel;
    LayoutLimitationsTitle: TLayout;
    PathLimFull: TPath;
    Label8: TLabel;
    Label7: TLabel;
    Label10: TLabel;
    Label12: TLabel;
    LayoutSendCommons: TLayout;
    ButtonAudio: TButton;
    Path8: TPath;
    ButtonSend: TButton;
    PathSend: TPath;
    OpenDialogAudio: TOpenDialog;
    ButtonImage: TButton;
    PathImage: TPath;
    RectangleImageMode: TRectangle;
    RectangleTypeBG: TRectangle;
    LabelSendTip: TLabel;
    Layout5: TLayout;
    Label2: TLabel;
    PathExaCompact: TPath;
    Layout6: TLayout;
    Label1: TLabel;
    PathCapCompact: TPath;
    Layout7: TLayout;
    Label11: TLabel;
    PathLimCompact: TPath;
    LayoutChatSettings: TLayout;
    ButtonSettings: TButton;
    Path9: TPath;
    LayoutButtom: TLayout;
    ButtonRetry: TButton;
    ShadowEffect1: TShadowEffect;
    LayoutScrollDown: TLayout;
    ButtonScrollDown: TButton;
    PathAudio: TPath;
    LayoutAudioRecording: TLayout;
    AnimatedImageRecording: TSkAnimatedImage;
    PathStopRecord: TPath;
    TimerCheckRecording: TTimer;
    LabelRecordingTime: TLabel;
    ButtonContinue: TButton;
    ShadowEffect2: TShadowEffect;
    FlowLayoutActions: TFlowLayout;
    ButtonExportImport: TButton;
    ShadowEffect3: TShadowEffect;
    Rectangle1: TRectangle;
    LabelTest: TLabel;
    Rectangle2: TRectangle;
    Label3: TLabel;
    LayoutAttachments: TLayout;
    LayoutAttachmentActions: TLayout;
    LayoutPrompt: TLayout;
    ListBoxAttachments: TListBox;
    ButtonRemoveAttachment: TButton;
    ButtonAttachFiles: TButton;
    PathAttachFiles: TPath;
    OpenDialogAttachments: TOpenDialog;
    procedure ButtonAttachFilesClick(Sender: TObject);
    procedure ButtonRemoveAttachmentClick(Sender: TObject);
    procedure LayoutSendResize(Sender: TObject);
    procedure MemoQueryChange(Sender: TObject);
    procedure ButtonSendClick(Sender: TObject);
    procedure TimerTypingTimer(Sender: TObject);
    procedure TimerStreamTimer(Sender: TObject);
    procedure LayoutTypingResize(Sender: TObject);
    procedure MemoQueryKeyDown(Sender: TObject; var Key: Word; var KeyChar: Char; Shift: TShiftState);
    procedure LayoutWelcomeResize(Sender: TObject);
    procedure FlowLayoutWelcomeResize(Sender: TObject);
    procedure ButtonExample1Click(Sender: TObject);
    procedure ButtonExample2Click(Sender: TObject);
    procedure ButtonExample3Click(Sender: TObject);
    procedure ButtonAudioClick(Sender: TObject);
    procedure ButtonImageClick(Sender: TObject);
    procedure ButtonSettingsClick(Sender: TObject);
    procedure ButtonRetryClick(Sender: TObject);
    procedure ButtonScrollDownClick(Sender: TObject);
    procedure VertScrollBoxChatViewportPositionChange(Sender: TObject; const OldViewportPosition, NewViewportPosition: TPointF; const ContentSizeChanged: Boolean);
    procedure TimerCheckRecordingTimer(Sender: TObject);
    procedure ButtonExample1Tap(Sender: TObject; const Point: TPointF);
    procedure ButtonExample2Tap(Sender: TObject; const Point: TPointF);
    procedure ButtonExample3Tap(Sender: TObject; const Point: TPointF);
    procedure MemoQueryKeyUp(Sender: TObject; var Key: Word; var KeyChar: Char; Shift: TShiftState);
    procedure MemoQueryEnter(Sender: TObject);
    procedure MemoQueryViewportPositionChange(Sender: TObject; const OldViewportPosition, NewViewportPosition: TPointF; const ContentSizeChanged: Boolean);
    procedure ButtonContinueClick(Sender: TObject);
    procedure ButtonExportImportClick(Sender: TObject);
  private
    FAPI: IOpenAI;
    FChatId: string;
    FLifetime: IInterface;
    FLifetimeState: TChatLifetime;
    FCancelRequest: TProc;
    FStreamText: IChatStreamText;
    FStreamMessage: TFrameMessage;
    FStreamFollowPosition: Single;
    FPendingCalls: TArray<TPendingChatCall>;
    FPendingReply: string;
    FExecutingCallId: string;
    FAutomaticToolUsed: Boolean;
    FOnChanged: TNotifyEvent;
    FLoading: Boolean;
    FUpdatingComposer: Boolean;
    FTitle: string;
    FMode: TWindowMode;
    FIsTyping: Boolean;
    FBuffer: TChatHistory;
    FDraftAttachments: TChatAttachments;
    FMessageAttachments: TDictionary<string, TChatAttachments>;
    FIsImageMode: Boolean;
    FTemperature: Single;
    FLastRequest: TProc;
    FMenuItem: TListBoxItem;
    FIsFirstMessage: Boolean;
    FPresencePenalty: Single;
    FModel: string;
    FMaxTokens: Integer;
    FMaxTokensQuery: Integer;
    FFrequencyPenalty: Single;
    FTopP: Single;
    FAudioRecord: TAudioRecord;
    FRecordingStartTime: TDateTime;
    FOnNeedFuncList: TOnNeedFuncList;
    FUseFunctions: Boolean;
    FAutoExecFuncs: Boolean;
    FOnTitleChanged: TNotifyEvent;
    procedure DoOnUpdateChatItems;
    function NewMessage(const Text: string; Role: TMessageKind; UseBuffer: Boolean = True; IsAudio: Boolean = False; Streaming: Boolean = False; const Files: TChatAttachments = nil): TFrameMessage;
    function NewMessageImage(Role: TMessageKind; Images: TArray<string>): TFrameMessage;
    procedure ClearChat;
    procedure SetTyping(const Value: Boolean);
    procedure SetAPI(const Value: IOpenAI);
    procedure SetChatId(const Value: string);
    procedure ShowError(const Text: string);
    procedure AppendMessages(Response: TImageGenerations); overload;
    function BottomScrollPosition: Single;
    function IsFollowingChat: Boolean;
    procedure ScrollDown(Animate: Boolean = False);
    procedure SetTitle(const Value: string);
    procedure SetMode(const Value: TWindowMode);
    procedure AppendAudio(Response: TAudioTranscriptionObject);
    procedure SetIsImageMode(const Value: Boolean);
    procedure SendRequestImage;
    procedure SendRequestPrompt;
    procedure SetTemperature(const Value: Single);
    function RequestAPI: IOpenAI;
    procedure RunRequest(const Work: TFunc<TObject>; const Complete: TProc<TObject>; const Retry: TProc = nil; const Cancel: TProc = nil; const OnFailure: TProc<string> = nil);
    procedure InvalidateRequests;
    procedure MarkChanged;
    procedure EstimateTokens(Sender: TObject; const Content: string; var TokenCount: Int64);
    function SendingBlocked: Boolean;
    procedure FinishToolCall(const CallId, Output: string);
    procedure RestoreContext(const Context: TJSONArray; RestoreAttachments: Boolean);
    function SaveContext(IncludeAttachments: Boolean): TJSONArray;
    function AttachmentsFolder: string;
    procedure AddAttachment(const SourcePath, DisplayName: string);
    procedure UpdateDraftAttachments;
    procedure RequestPrompt;
    procedure FlushPromptText;
    procedure FinishPrompt(Choice: TChatChoice; const ErrorText: string);
    procedure RequestImage(const Prompt: string);
    procedure RequestAudio(const AudioFile: string; Temporary: Boolean = False);
    procedure SetLastRequest(const Value: TProc);
    procedure SetMenuItem(const Value: TListBoxItem);
    procedure SetFrequencyPenalty(const Value: Single);
    procedure SetMaxTokens(const Value: Integer);
    procedure SetMaxTokensQuery(const Value: Integer);
    procedure SetModel(const Value: string);
    procedure SetPresencePenalty(const Value: Single);
    procedure ChatToUp;
    procedure SetTopP(const Value: Single);
    procedure FOnMessageDelete(Sender: TObject);
    procedure StopRecording;
    procedure StartRecording;
    function GenerateAudioFileName: string;
    procedure FOnStartRecord(Sender: TObject);
    procedure UpdateSendControls;
    procedure SetOnNeedFuncList(const Value: TOnNeedFuncList);
    function GetFuncs: TArray<IChatFunction>;
    procedure OfferTools(Message: TChatMessage; Legacy: Boolean);
    function NewMessageFunc(const CallId, FuncName, FuncArgs: string): TFrameMessage;
    procedure FOnMessageTextUpdated(Sender: TObject; const MessageId, Text: string);
    procedure FOnExecuteFunc(Sender: TObject; const FuncName, FuncArgs: string; Callback: TProc<Boolean, string>);
    procedure SetUseFunctions(const Value: Boolean);
    procedure SetAutoExecFuncs(const Value: Boolean);
    procedure SetOnTitleChanged(const Value: TNotifyEvent);
    procedure SendText;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Release; override;
    function MakeContentScreenshot: TBitmap;
    function SaveAsJson(IncludeLocalPolicy: Boolean = True): TJSONObject;
    procedure LoadFromJson(JSON: TJSONObject; RestoreLocalPolicy: Boolean = False);
    property OnChanged: TNotifyEvent read FOnChanged write FOnChanged;
    property API: IOpenAI read FAPI write SetAPI;
    property ChatId: string read FChatId write SetChatId;
    property Title: string read FTitle write SetTitle;
    property Mode: TWindowMode read FMode write SetMode;
    property Temperature: Single read FTemperature write SetTemperature;
    property MaxTokens: Integer read FMaxTokens write SetMaxTokens;
    property MaxTokensQuery: Integer read FMaxTokensQuery write SetMaxTokensQuery;
    property PresencePenalty: Single read FPresencePenalty write SetPresencePenalty;
    property FrequencyPenalty: Single read FFrequencyPenalty write SetFrequencyPenalty;
    property Model: string read FModel write SetModel;
    property TopP: Single read FTopP write SetTopP;
    property IsImageMode: Boolean read FIsImageMode write SetIsImageMode;
    property LastRequest: TProc read FLastRequest write SetLastRequest;
    property MenuItem: TListBoxItem read FMenuItem write SetMenuItem;
    property IsFirstMessage: Boolean read FIsFirstMessage write FIsFirstMessage;
    property OnNeedFuncList: TOnNeedFuncList read FOnNeedFuncList write SetOnNeedFuncList;
    property UseFunctions: Boolean read FUseFunctions write SetUseFunctions;
    property AutoExecFuncs: Boolean read FAutoExecFuncs write SetAutoExecFuncs;
    property OnTitleChanged: TNotifyEvent read FOnTitleChanged write SetOnTitleChanged;
    procedure Init;
  end;

const
  MAX_TOKENS = 1024;
  MODEL_TOKENS_LIMIT = 4096;
  ErrorHintTimeout = 'If the error is due to a timeout, you can increase the response timeout in the general program settings.';

implementation

uses
  FMX.Ani, System.Math, OpenAI.API, System.IOUtils, ChatGPT.Manager,
  ChatGPT.Overlay, FMX.BehaviorManager, HGM.FMX.Ani, System.Net.HttpClient,
  {$IFDEF ANDROID}
  ChatGPT.Android, FMX.Platform.UI.Android,
  {$ENDIF}
  {$IF Defined(IOS) or Defined(IOS64)}
  ChatGPT.iOS,
  {$ENDIF}
  System.DateUtils, ChatGPT.ImportExport, FMX.Text;

{$R *.fmx}

type
  TChatStreamText = class(TInterfacedObject, IChatStreamText)
  private
    FPending: string;
  public
    procedure Append(const Delta: string);
    function Take: string;
  end;

procedure TChatStreamText.Append(const Delta: string);
begin
  if Delta.IsEmpty then
    Exit;
  TMonitor.Enter(Self);
  try
    FPending := FPending + Delta;
  finally
    TMonitor.Exit(Self);
  end;
end;

function TChatStreamText.Take: string;
begin
  TMonitor.Enter(Self);
  try
    Result := FPending;
    FPending := '';
  finally
    TMonitor.Exit(Self);
  end;
end;

function HumanTime(Value: TTime): string;
var
  H, M, S, Ms: Word;
begin
  DecodeTime(Value, H, M, S, Ms);
  Result := '';
  if H > 0 then
    Result := Result + H.ToString + ' ч. ';
  if M > 0 then
    Result := Result + M.ToString + ' мин. ';
  if S > 0 then
    Result := Result + S.ToString + ' сек. ';
  if Result.IsEmpty then
    Result := Result + '< 1 сек. ';
end;

function SecondsToTime(Value: Double): TTime;
begin
  Result := Value / SecsPerDay;
end;

procedure TFrameChat.ShowError(const Text: string);
begin
  var Frame := NewMessage(Text, TMessageKind.Error, False);
  Frame.IsError := True;
end;

procedure TFrameChat.AppendMessages(Response: TImageGenerations);
begin
  var Images: TArray<string>;
  for var Item in Response.Data do
    if not Item.Url.IsEmpty then
      Images := Images + [Item.Url];
  if Length(Images) > 0 then
    NewMessageImage(TMessageKind.Assistant, Images)
  else
    ShowError('The image provider returned no image URL.');
end;

function TFrameChat.NewMessageFunc(const CallId, FuncName, FuncArgs: string): TFrameMessage;
begin
  ChatToUp;
  LayoutWelcome.Visible := False;
  Result := TFrameMessage.Create(VertScrollBoxChat);
  Result.SetMode(FMode);
  Result.Position.Y := VertScrollBoxChat.ContentBounds.Height;
  Result.Parent := VertScrollBoxChat;
  Result.Align := TAlignLayout.MostTop;
  Result.Id := CallId;
  Result.OnDelete := FOnMessageDelete;
  Result.OnTextUpdated := FOnMessageTextUpdated;
  TFrameMessage(Result).MessageRole := TMessageKind.Func;
  TFrameMessage(Result).FuncName := FuncName;
  TFrameMessage(Result).FuncArgs := FuncArgs;
  TFrameMessage(Result).FuncState := TMessageFuncState.Wait;
  TFrameMessage(Result).OnFuncExecute := FOnExecuteFunc;
  Result.StartAnimate;
  DoOnUpdateChatItems;
end;

function TFrameChat.NewMessageImage(Role: TMessageKind; Images: TArray<string>): TFrameMessage;
begin
  ChatToUp;
  LayoutWelcome.Visible := False;
  Result := TFrameMessage.Create(VertScrollBoxChat);
  Result.SetMode(FMode);
  Result.Position.Y := VertScrollBoxChat.ContentBounds.Height;
  Result.Parent := VertScrollBoxChat;
  Result.Align := TAlignLayout.MostTop;
  Result.Id := TGUID.NewGuid.ToString;
  Result.OnDelete := FOnMessageDelete;
  Result.OnTextUpdated := FOnMessageTextUpdated;
  TFrameMessage(Result).MessageRole := Role;
  Result.AllowImageDownloads := True;
  Result.Images := Images;
  Result.StartAnimate;
  DoOnUpdateChatItems;
end;

procedure TFrameChat.OfferTools(Message: TChatMessage; Legacy: Boolean);
begin
  var Calls: TArray<TPendingChatCall>;
  if Legacy and (Message.FunctionCall <> nil) and not Message.FunctionCall.Name.IsEmpty then
  begin
    var Call: TPendingChatCall;
    Call.Call := TChatToolCallBuild.Create(TGUID.NewGuid.ToString, '',
      TFunctionCallBuild.Create(Message.FunctionCall.Name, Message.FunctionCall.Arguments));
    Calls := [Call];
  end
  else
    for var Tool in Message.ToolCalls do
    begin
      if (Tool = nil) or (Tool.&Function = nil) or Tool.Id.IsEmpty or
        Tool.&Function.Name.IsEmpty or (not Tool.&Type.IsEmpty and (Tool.&Type <> 'function')) then
      begin
        ShowError('The provider returned an unsupported function call.');
        Exit;
      end;
      for var Existing in Calls do
        if Existing.Call.Id = Tool.Id then
        begin
          ShowError('The provider returned a duplicate function call ID.');
          Exit;
        end;
      var Call: TPendingChatCall;
      Call.Call := TChatToolCallBuild.Create(Tool.Id, 'function',
        TFunctionCallBuild.Create(Tool.&Function.Name, Tool.&Function.Arguments));
      Calls := Calls + [Call];
    end;

  if Length(Calls) = 0 then
  begin
    ShowError('The provider returned an unsupported or empty function call.');
    Exit;
  end;
  if not UseFunctions then
  begin
    ShowError('Function calls are disabled for this chat.');
    Exit;
  end;
  FPendingCalls := Calls;
  FPendingReply := Message.Content;
  var Frames: TArray<TFrameMessage>;
  for var Call in Calls do
    Frames := Frames + [NewMessageFunc(Call.Call.Id, Call.Call.&Function.Name, Call.Call.&Function.Arguments)];
  // Only the read-only weather function has an automatic execution policy.
  if AutoExecFuncs and not FAutomaticToolUsed and (Length(Frames) = 1) and
    (Frames[0].FuncName = 'get_current_weather') then
  begin
    FAutomaticToolUsed := True;
    Frames[0].ExecuteFunc;
  end;
end;

procedure TFrameChat.FinishToolCall(const CallId, Output: string);
begin
  for var Index := 0 to High(FPendingCalls) do
    if FPendingCalls[Index].Call.Id = CallId then
    begin
      FPendingCalls[Index].ResultText := Output;
      FPendingCalls[Index].Resolved := True;
      Break;
    end;
  for var Pending in FPendingCalls do
    if not Pending.Resolved then
      Exit;
  if Length(FPendingCalls) = 0 then
    Exit;

  if FPendingCalls[0].Call.&Type.IsEmpty then
  begin
    var First := FPendingCalls[0];
    FBuffer.NewAsistantFunc(First.Call.&Function.Name, First.Call.&Function.Arguments, TGUID.NewGuid.ToString);
    FBuffer.NewFunc(First.Call.&Function.Name, First.ResultText, TGUID.NewGuid.ToString);
  end
  else
  begin
    var Calls: TArray<TChatToolCallBuild>;
    for var Pending in FPendingCalls do
      Calls := Calls + [Pending.Call];
    FBuffer.NewAsistantTool(FPendingReply, Calls, TGUID.NewGuid.ToString);
    for var Pending in FPendingCalls do
      FBuffer.NewTool(Pending.ResultText, Pending.Call.Id, '', TGUID.NewGuid.ToString);
  end;
  FPendingCalls := nil;
  FPendingReply := '';
  MarkChanged;
  RequestPrompt;
end;

procedure TFrameChat.AppendAudio(Response: TAudioTranscriptionObject);
begin
  NewMessage(Response.Text, TMessageKind.Assistant, True, True);
end;

function TFrameChat.SaveContext(IncludeAttachments: Boolean): TJSONArray;
begin
  Result := TJSONArray.Create;
  try
    for var Item in FBuffer do
    begin
      var Entry := TJSONObject.Create;
      Result.AddElement(Entry);
      Entry.AddPair('role', Item.Role.ToString);
      Entry.AddPair('content', Item.Content);
      Entry.AddPair('id', Item.Tag);
      Entry.AddPair('name', Item.Name);
      Entry.AddPair('tool_call_id', Item.ToolCallId);
      Entry.AddPair('func_name', Item.FunctionCall.Name);
      Entry.AddPair('func_args', Item.FunctionCall.Arguments);
      var Files: TChatAttachments;
      if IncludeAttachments and FMessageAttachments.TryGetValue(Item.Tag, Files) then
        Entry.AddPair('attachments', AttachmentsToJson(Files));
      if Length(Item.ToolCalls) > 0 then
      begin
        var Calls := TJSONArray.Create;
        Entry.AddPair('tool_calls', Calls);
        for var Call in Item.ToolCalls do
          Calls.AddElement(TJSONObject.Create.AddPair('id', Call.Id)
            .AddPair('name', Call.&Function.Name).AddPair('arguments', Call.&Function.Arguments));
      end;
    end;
  except
    Result.Free;
    raise;
  end;
end;

procedure TFrameChat.RestoreContext(const Context: TJSONArray; RestoreAttachments: Boolean);
begin
  for var Value in Context do
    if Value is TJSONObject then
    begin
      var Entry := TJSONObject(Value);
      var Item := Default(TChatMessageBuild);
      Item.Role := TMessageRole.FromString(Entry.GetValue('role', 'user'));
      Item.Content := Entry.GetValue('content', '');
      Item.Tag := Entry.GetValue('id', TGUID.NewGuid.ToString);
      Item.Name := Entry.GetValue('name', '');
      Item.ToolCallId := Entry.GetValue('tool_call_id', '');
      Item.FunctionCall := TFunctionCallBuild.Create(Entry.GetValue('func_name', ''), Entry.GetValue('func_args', ''));
      var Calls: TJSONArray;
      if Entry.TryGetValue<TJSONArray>('tool_calls', Calls) then
        for var Call in Calls do
          if Call is TJSONObject then
            Item.ToolCalls := Item.ToolCalls + [TChatToolCallBuild.Create(Call.GetValue('id', ''), 'function',
              TFunctionCallBuild.Create(Call.GetValue('name', ''), Call.GetValue('arguments', '')))];
      if RestoreAttachments and (Item.Role = TMessageRole.User) then
      begin
        var Files := AttachmentsFromJson(Entry, 'attachments');
        if Length(Files) > 0 then
          FMessageAttachments.AddOrSetValue(Item.Tag, Files);
      end;
      FBuffer.Add(Item);
    end;
end;

function TFrameChat.SaveAsJson(IncludeLocalPolicy: Boolean): TJSONObject;
begin
  Result := TJSONObject.Create;
  try
    var JArray := TJSONArray.Create;
    Result.AddPair('chat_id', FChatId);
    Result.AddPair('temperature', TJSONNumber.Create(FTemperature));
    Result.AddPair('title', FTitle);
    Result.AddPair('items', JArray);

    Result.AddPair('frequency_penalty', TJSONNumber.Create(FrequencyPenalty));
    Result.AddPair('presence_penalty', TJSONNumber.Create(PresencePenalty));
    Result.AddPair('max_tokens', TJSONNumber.Create(MaxTokens));
    Result.AddPair('max_tokens_query', TJSONNumber.Create(MaxTokensQuery));
    Result.AddPair('top_p', TJSONNumber.Create(TopP));
    Result.AddPair('model', Model);
    Result.AddPair('is_image_mode', IsImageMode);
    Result.AddPair('draft', MemoQuery.Text);
    if IncludeLocalPolicy then
    begin
      if Length(FDraftAttachments) > 0 then
        Result.AddPair('draft_attachments', AttachmentsToJson(FDraftAttachments));
      Result.AddPair('use_functions', UseFunctions);
      Result.AddPair('auto_exec_funcs', AutoExecFuncs);
    end;
    Result.AddPair('context', SaveContext(IncludeLocalPolicy));

    for var Control in VertScrollBoxChat.Content.Controls do
      if (Control is TFrameMessage) and (Control <> FStreamMessage) then
        if not TFrameMessage(Control).IsError then
          if not (TFrameMessage(Control).MessageRole in [TMessageKind.Error, TMessageKind.Func]) then
            JArray.Add(TFrameMessage(Control).ToJsonObject);
  except
    Result.Free;
    raise;
  end;
end;

procedure TFrameChat.FOnExecuteFunc(Sender: TObject; const FuncName, FuncArgs: string; Callback: TProc<Boolean, string>);
begin
  if FIsTyping then
  begin
    Callback(False, 'Another request is running.');
    Exit;
  end;
  var CallId := TFrameMessage(Sender).Id;
  var IsPending := False;
  for var Pending in FPendingCalls do
    if (Pending.Call.Id = CallId) and not Pending.Resolved then
    begin
      IsPending := True;
      Break;
    end;
  if not IsPending then
  begin
    Callback(False, 'This function call is no longer pending.');
    Exit;
  end;

  for var Item in GetFuncs do
    if Item.Name = FuncName then
    begin
      var TrustedFunction := Item;
      FExecutingCallId := CallId;
      RunRequest(
        function: TObject
        begin
          Result := TStringStream.Create(TrustedFunction.Execute(FuncArgs));
        end,
        procedure(Response: TObject)
        begin
          var Output := TStringStream(Response).DataString;
          if Output.IsEmpty then
            Output := '{"error":"The function returned no result."}';
          for var Control in VertScrollBoxChat.Content.Controls do
            if (Control is TFrameMessage) and (TFrameMessage(Control).Id = CallId) then
            begin
              Callback(True, '');
              Break;
            end;
          FExecutingCallId := '';
          FinishToolCall(CallId, Output);
        end, nil, nil,
        procedure(ErrorText: string)
        begin
          FExecutingCallId := '';
          for var Control in VertScrollBoxChat.Content.Controls do
            if (Control is TFrameMessage) and (TFrameMessage(Control).Id = CallId) then
            begin
              Callback(False, ErrorText);
              Exit;
            end;
          FinishToolCall(CallId, '{"error":"The function failed."}');
        end);
      Exit;
    end;
  Callback(False, 'The function is disabled or unavailable.');
end;

procedure TFrameChat.FOnMessageDelete(Sender: TObject);
var
  Frame: TFrameMessage absolute Sender;
begin
  if not (Sender is TFrameMessage) then
    Exit;
  FBuffer.DeleteByTag(Frame.Id);
  FMessageAttachments.Remove(Frame.Id);
  if (Frame.MessageRole = TMessageKind.Func) and (Frame.Id <> FExecutingCallId) then
    for var Pending in FPendingCalls do
      if (Pending.Call.Id = Frame.Id) and not Pending.Resolved then
      begin
        FinishToolCall(Frame.Id, '{"error":"The user declined this function call."}');
        Break;
      end;
  MarkChanged;
  if VertScrollBoxChat.Content.ControlsCount <= 3 then
    LayoutWelcome.Visible := True;
end;

procedure TFrameChat.FOnMessageTextUpdated(Sender: TObject; const MessageId, Text: string);
var
  Frame: TFrameMessage absolute Sender;
begin
  if not (Sender is TFrameMessage) then
    Exit;
  FBuffer.SetContentByTag(MessageId, Text);
  MarkChanged;
end;

function TFrameChat.GenerateAudioFileName: string;
begin
  Result := TPath.Combine(Manager.AudioCacheFolder, 'audio_record' + FormatDateTime('DDMMYYYY_HHNNSS', Now) + '.wav');
end;

procedure TFrameChat.Init;
begin
  {$IFNDEF MOBILE}
  MemoQuery.SetFocus;
  {$ENDIF}
  MemoQuery.PrepareForPaint;
  MemoQueryChange(nil);
end;

procedure TFrameChat.LoadFromJson(JSON: TJSONObject; RestoreLocalPolicy: Boolean);
begin
  var ItemCount: Integer := 0;
  var Context: TJSONArray;
  var HasContext := JSON.TryGetValue<TJSONArray>('context', Context);
  FLoading := True;
  try
    if FChatId.IsEmpty then
      FChatId := JSON.GetValue('chat_id', TGUID.NewGuid.ToString);
    Title := JSON.GetValue('title', FTitle);
    FTemperature := JSON.GetValue('temperature', FTemperature);
    FrequencyPenalty := JSON.GetValue<Single>('frequency_penalty', FrequencyPenalty);
    PresencePenalty := JSON.GetValue<Single>('presence_penalty', PresencePenalty);
    TopP := JSON.GetValue<Single>('top_p', TopP);
    Model := JSON.GetValue('model', Model);
    MaxTokens := JSON.GetValue<Integer>('max_tokens', MaxTokens);
    MaxTokensQuery := JSON.GetValue<Integer>('max_tokens_query', MaxTokensQuery);
    IsImageMode := JSON.GetValue('is_image_mode', IsImageMode);
    if RestoreLocalPolicy then
    begin
      UseFunctions := JSON.GetValue('use_functions', UseFunctions);
      AutoExecFuncs := JSON.GetValue('auto_exec_funcs', AutoExecFuncs);
      FDraftAttachments := nil;
      for var Entry in AttachmentsFromJson(JSON, 'draft_attachments') do
        if TFile.Exists(Entry.FilePath(AttachmentsFolder)) then
          FDraftAttachments := FDraftAttachments + [Entry];
      UpdateDraftAttachments;
    end;
    MemoQuery.Text := JSON.GetValue('draft', MemoQuery.Text);
    MemoQuery.SelStart := MemoQuery.Text.Length;
    MemoQuery.SelLength := 0;

    var JArray: TJSONArray;
    if JSON.TryGetValue<TJSONArray>('items', JArray) then
      for var JItem in JArray do
      begin
        if not (JItem is TJSONObject) then
          Continue;
        var Item := Default(TChatMessageBuild);
        var IsAudio := JItem.GetValue('is_audio', False);

        Item.Role := TMessageRole.FromString(JItem.GetValue('role', 'user'));
        Item.Content := JItem.GetValue('content', '');
        Item.Tag := JItem.GetValue('id', TGUID.NewGuid.ToString);
        Item.Name := JItem.GetValue('name', '');
        var Images := JItem.GetValue<TArray<string>>('images', []);
        if not HasContext and (Length(Images) = 0) and not (IsAudio and (Item.Role = TMessageRole.User)) and
          (Item.Role in [TMessageRole.System, TMessageRole.User, TMessageRole.Assistant]) then
          FBuffer.Add(Item);

        var Frame := TFrameMessage.Create(VertScrollBoxChat);
        Frame.Position.Y := VertScrollBoxChat.ContentBounds.Height;
        VertScrollBoxChat.AddObject(Frame);
        Frame.Align := TAlignLayout.MostTop;
        case Item.Role of
          TMessageRole.System:
            Frame.MessageRole := TMessageKind.System;
          TMessageRole.User:
            Frame.MessageRole := TMessageKind.User;
          TMessageRole.Assistant:
            Frame.MessageRole := TMessageKind.Assistant;
          TMessageRole.Func:
            Frame.MessageRole := TMessageKind.Func;
        end;
        Frame.OnDelete := FOnMessageDelete;
        Frame.OnTextUpdated := FOnMessageTextUpdated;
        Frame.Id := Item.Tag;
        Frame.Text := Item.Content;
        Frame.AttachmentNames := JItem.GetValue<TArray<string>>('attachment_names', []);
        Frame.IsAudio := IsAudio;
        Frame.Images := Images;
        Frame.SetMode(FMode);
        Frame.UpdateContentSize;
        Inc(ItemCount);
      end;
    if HasContext then
      RestoreContext(Context, RestoreLocalPolicy);
    DoOnUpdateChatItems;
    if ItemCount > 0 then
    begin
      LayoutWelcome.Visible := False;
      IsFirstMessage := False;
      ScrollDown;
    end;
  finally
    FLoading := False;
  end;
  MarkChanged;
end;

function TFrameChat.BottomScrollPosition: Single;
begin
  Result := Max(VertScrollBoxChat.ContentBounds.Top,
    VertScrollBoxChat.ContentBounds.Bottom - VertScrollBoxChat.ClientHeight);
end;

function TFrameChat.IsFollowingChat: Boolean;
begin
  var Position := VertScrollBoxChat.ViewportPosition.Y;
  // The window or composer can move the bottom before the next batch arrives.
  var AtLastBottom := (FStreamText <> nil) and (FStreamFollowPosition >= 0) and
    SameValue(Position, FStreamFollowPosition, 2);
  Result := (AtLastBottom or (Position >= BottomScrollPosition - 2)) and
    not VertScrollBoxChat.AniCalculations.Down and VertScrollBoxChat.AniCalculations.LowVelocity and
    ((Root = nil) or (Root.Captured = nil) or not VertScrollBoxChat.IsChild(Root.Captured.GetObject));
end;

procedure TFrameChat.ScrollDown(Animate: Boolean = False);
begin
  VertScrollBoxChat.RealignContent;
  var Bottom := BottomScrollPosition;
  TAnimator.DetachPropertyAnimation(VertScrollBoxChat, 'ViewPositionY');
  if Animate then
    TAnimator.AnimateFloat(VertScrollBoxChat, 'ViewPositionY', Bottom, 1, TAnimationType.out, TInterpolationType.Circular)
  else
  begin
    VertScrollBoxChat.ViewportPosition := PointF(0, Bottom);
    if FStreamText <> nil then
      FStreamFollowPosition := VertScrollBoxChat.ViewportPosition.Y;
  end;
end;

function TFrameChat.MakeContentScreenshot: TBitmap;

  function GetMaxBitmapRect: TRectF;
  var
    MaxDimensionSize: Integer;
  begin
    MaxDimensionSize := TCanvasManager.DefaultCanvas.GetAttribute(TCanvasAttribute.MaxBitmapSize);
    Result := TRectF.Create(0, 0, MaxDimensionSize, MaxDimensionSize);
  end;

var
  SceneScale: Single;
  BitmapRect: TRectF;
begin
  if Scene <> nil then
    SceneScale := Scene.GetSceneScale
  else
    SceneScale := 1;

  // TBitmap has limitation of size. It's a max texture size. If we takes screenshot of control, which exceeds this
  // limitation, we get "Bitmap size to big" exception. So we normalize size for avoiding it.
  BitmapRect := TRectF.Create(0, 0, VertScrollBoxChat.Content.ScrollBox.ContentBounds.Width * SceneScale, VertScrollBoxChat.Content.ScrollBox.ContentBounds.Height * SceneScale);
  BitmapRect := BitmapRect.PlaceInto(GetMaxBitmapRect);

  Result := TBitmap.Create(Round(BitmapRect.Width), Round(BitmapRect.Height));
  Result.BitmapScale := SceneScale;
  Result.Clear(0);
  if Result.Canvas.BeginScene then
  try
    VertScrollBoxChat.Content.PaintTo(Result.Canvas, TRectF.Create(0, 0, Result.Width / SceneScale, Result.Height / SceneScale));
  finally
    Result.Canvas.EndScene;
  end;
end;

procedure TFrameChat.ButtonSettingsClick(Sender: TObject);
begin
  TFrameChatSettings.Execute(Self,
    procedure(Frame: TFrameChatSettings)
    begin
      Frame.Mode := FMode;
      Frame.TrackBarTemp.Value := Temperature * 10;
      Frame.TrackBarPP.Value := PresencePenalty * 10;
      Frame.TrackBarFP.Value := FrequencyPenalty * 10;
      if MaxTokens <> 0 then
        Frame.EditMaxTokens.Text := MaxTokens.ToString
      else
        Frame.EditMaxTokens.Text := '';
      if MaxTokensQuery <> 0 then
        Frame.EditQueryMaxToken.Text := MaxTokensQuery.ToString
      else
        Frame.EditQueryMaxToken.Text := '';
      Frame.ComboEditModel.Text := Model;
      Frame.ConfigureModelLookup(API);
      Frame.TrackBarTopP.Value := TopP * 10;
      Frame.SwitchUseFunctions.IsChecked := UseFunctions;
      Frame.SwitchAutoExecFuncs.IsChecked := AutoExecFuncs;
    end,
    procedure(Frame: TFrameChatSettings; Success: Boolean)
    begin
      MemoQuery.SetFocus;
      if not Success then
        Exit;
      Temperature := Frame.TrackBarTemp.Value / 10;
      PresencePenalty := Frame.TrackBarPP.Value / 10;
      FrequencyPenalty := Frame.TrackBarFP.Value / 10;
      MaxTokens := StrToIntDef(Frame.EditMaxTokens.Text, 0);
      MaxTokensQuery := StrToIntDef(Frame.EditQueryMaxToken.Text, 0);
      TopP := Frame.TrackBarTopP.Value / 10;
      Model := Frame.ComboEditModel.Text;
      UseFunctions := Frame.SwitchUseFunctions.IsChecked;
      AutoExecFuncs := Frame.SwitchAutoExecFuncs.IsChecked;
    end);
end;

function TFrameChat.AttachmentsFolder: string;
begin
  Result := TPath.Combine(Manager.AppFolder, 'attachments');
end;

procedure TFrameChat.AddAttachment(const SourcePath, DisplayName: string);
begin
  var Folder := AttachmentsFolder;
  var Remaining: Int64 := MaxChatAttachmentBytes;
  for var Entry in FDraftAttachments do
    Dec(Remaining, TFile.GetSize(Entry.FilePath(Folder)));
  var FileEntry := TChatAttachment.Store(Folder, SourcePath, DisplayName, Remaining);
  FDraftAttachments := FDraftAttachments + [FileEntry];
  UpdateDraftAttachments;
  MarkChanged;
end;

procedure TFrameChat.UpdateDraftAttachments;
begin
  ListBoxAttachments.BeginUpdate;
  try
    while ListBoxAttachments.Count > 0 do
    begin
      var Item := ListBoxAttachments.ListItems[0];
      if (Root <> nil) and (Root.Captured <> nil) and Item.IsChild(Root.Captured.GetObject) then
        Root.Captured := nil;
      Item.Parent := nil;
      Item.Release;
    end;
    for var Entry in FDraftAttachments do
    begin
      var Item := TListBoxItem.Create(ListBoxAttachments);
      Item.Text := Entry.Name;
      Item.StyledSettings := Item.StyledSettings - [TStyledSetting.Other];
      Item.TextSettings.WordWrap := False;
      Item.TextSettings.Trimming := TTextTrimming.Character;
      Item.Hint := Entry.Name;
      Item.ParentShowHint := False;
      Item.ShowHint := True;
      Item.Parent := ListBoxAttachments;
    end;
    ListBoxAttachments.ItemIndex := ListBoxAttachments.Count - 1;
  finally
    ListBoxAttachments.EndUpdate;
  end;
  LayoutAttachments.Visible := Length(FDraftAttachments) > 0;
  LayoutAttachments.Height := Min(Length(FDraftAttachments), 4) * ListBoxAttachments.ItemHeight + 4;
  MemoQueryChange(nil);
  if ListBoxAttachments.ItemIndex >= 0 then
    ListBoxAttachments.ScrollToItem(ListBoxAttachments.ListItems[ListBoxAttachments.ItemIndex]);
end;

procedure TFrameChat.ButtonRemoveAttachmentClick(Sender: TObject);
begin
  var Index := ListBoxAttachments.ItemIndex;
  if (Index < 0) or (Index >= Length(FDraftAttachments)) then
    Exit;
  var FileName := FDraftAttachments[Index].FilePath(AttachmentsFolder);
  FDraftAttachments := Copy(FDraftAttachments, 0, Index) +
    Copy(FDraftAttachments, Index + 1, Length(FDraftAttachments) - Index - 1);
  UpdateDraftAttachments;
  MarkChanged;
  try
    TFile.Delete(FileName);
  except
    on E: EInOutError do
      ShowError(E.Message);
  end;
end;

procedure TFrameChat.ButtonAttachFilesClick(Sender: TObject);
begin
  if IsImageMode then
    Exit;
  {$IFDEF ANDROID}
  try
    var KeepAlive := FLifetime;
    var Life := FLifetimeState;
    OpenFileDialog('*/*', MaxChatAttachmentBytes,
      procedure(FilePath, DisplayName: string)
      begin
        try
          if (KeepAlive <> nil) and Life.Active and not IsImageMode then
            AddAttachment(FilePath, DisplayName);
        finally
          TFile.Delete(FilePath);
        end;
      end);
  except
    on E: Exception do
      ShowError(E.Message);
  end;
  {$ELSEIF Defined(IOS) or Defined(IOS64)}
  try
    var KeepAlive := FLifetime;
    var Life := FLifetimeState;
    if (Root = nil) or not (Root.GetObject is TCommonCustomForm) then
      Exit;
    OpenAttachmentPicker(TCommonCustomForm(Root.GetObject),
      procedure(FilePath, DisplayName: string)
      begin
        if (KeepAlive <> nil) and Life.Active and not IsImageMode then
          AddAttachment(FilePath, DisplayName);
      end);
  except
    on E: Exception do
      ShowError(E.Message);
  end;
  {$ELSE}
  if OpenDialogAttachments.Execute then
    for var FileName in OpenDialogAttachments.Files do
    try
      AddAttachment(FileName, TPath.GetFileName(FileName));
    except
      on E: Exception do
        ShowError(E.Message);
    end;
  {$ENDIF}
end;

procedure TFrameChat.ButtonAudioClick(Sender: TObject);
begin
  if SendingBlocked then
    Exit;
  {$IFNDEF ANDROID}
  if not OpenDialogAudio.Execute then
    Exit;
  var AudioFile := OpenDialogAudio.FileName;
  //MemoQuery.Text := '';
  NewMessage(TPath.GetFileName(AudioFile), TMessageKind.User, False, True);
  RequestAudio(AudioFile);
  {$ELSE}
  try
    var KeepAlive := FLifetime;
    var Life := FLifetimeState;
    OpenFileDialog('audio/*',
      procedure(FilePath: string)
      begin
        if (KeepAlive = nil) or not Life.Active then
        begin
          TFile.Delete(FilePath);
          Exit;
        end;
        if SendingBlocked then
        begin
          TFile.Delete(FilePath);
          Exit;
        end;
        NewMessage(TPath.GetFileName(FilePath), TMessageKind.User, False, True);
        RequestAudio(FilePath, True);
      end);
  except
    on E: Exception do
      ShowError(E.Message);
  end;
  {$ENDIF}
end;

procedure TFrameChat.ButtonContinueClick(Sender: TObject);
begin
  if not SendingBlocked then
  begin
    FAutomaticToolUsed := False;
    RequestPrompt;
  end;
end;

procedure TFrameChat.RequestAudio(const AudioFile: string; Temporary: Boolean);
begin
  var Client := RequestAPI;
  var Heat := Temperature / 2;
  var Cancellation: IRequestCancellation := TRequestCancellation.Create;
  var RemoveTemporary: TProc :=
    procedure
    begin
      if Temporary and TFile.Exists(AudioFile) then
      try
        TFile.Delete(AudioFile);
      except
        // The file remains in the OS temporary directory if it could not be removed.
      end;
    end;
  RunRequest(
    function: TObject
    begin
      Client.API.Cancellation := Cancellation;
      Result := Client.Audio.CreateTranscription(
        procedure(Params: TAudioTranscription)
        begin
          Params.&File(AudioFile);
          Params.Temperature(Heat);
          Params.Language('ru');
        end);
      RemoveTemporary();
    end,
    procedure(Response: TObject)
    begin
      AppendAudio(TAudioTranscriptionObject(Response));
    end,
    procedure
    begin
      RequestAudio(AudioFile, Temporary);
    end,
    procedure
    begin
      Cancellation.Cancel;
      RemoveTemporary();
    end);
end;

procedure TFrameChat.ButtonExample1Click(Sender: TObject);
begin
  if MemoQuery.Text.IsEmpty then
    MemoQuery.Text := 'Explain quantum computing in simple terms';
end;

procedure TFrameChat.ButtonExample1Tap(Sender: TObject; const Point: TPointF);
begin
  ButtonExample1Click(Sender);
end;

procedure TFrameChat.ButtonExample2Click(Sender: TObject);
begin
  if MemoQuery.Text.IsEmpty then
    MemoQuery.Text := 'Got any creative ideas for a 10 year old’s birthday?';
end;

procedure TFrameChat.ButtonExample2Tap(Sender: TObject; const Point: TPointF);
begin
  ButtonExample2Click(Sender);
end;

procedure TFrameChat.ButtonExample3Click(Sender: TObject);
begin
  if MemoQuery.Text.IsEmpty then
    MemoQuery.Text := 'How do I make an HTTP request in Javascript?';
end;

procedure TFrameChat.ButtonExample3Tap(Sender: TObject; const Point: TPointF);
begin
  ButtonExample3Click(Sender);
end;

procedure TFrameChat.ButtonExportImportClick(Sender: TObject);
begin
  TFrameImportExport.Execute(Self,
    procedure(Frame: TFrameImportExport)
    begin
      Frame.Mode := FMode;
    end,
    procedure(Frame: TFrameImportExport; Success: Boolean)
    begin
      MemoQuery.SetFocus;
      if not Success then
        Exit;
      if not Frame.RadioButtonExport.IsChecked and SendingBlocked then
      begin
        ShowError('Finish the current request or function calls before importing.');
        Exit;
      end;
      if Frame.RadioButtonExport.IsChecked then
      begin
        if Frame.EditExport.Text.EndsWith('.json') then
        begin
          var JSON := SaveAsJson(False);
          if Assigned(JSON) then
          try
            TFile.WriteAllText(Frame.EditExport.Text, JSON.ToJSON, TEncoding.UTF8);
          finally
            JSON.Free;
          end;
        end
        else
        begin
          var Stream := TFile.Create(Frame.EditExport.Text);
          try
            for var Control in VertScrollBoxChat.Content.Controls do
              if Control is TFrameMessage then
                if not TFrameMessage(Control).IsError then
                begin
                  var Buff := TEncoding.UTF8.GetBytes(TFrameMessage(Control).MessageRole.ToString + #13#10 + TFrameMessage(Control).Text + #13#10 + #13#10 + #13#10);
                  Stream.WriteBuffer(Buff, Length(Buff));
                end;
          finally
            Stream.Free;
          end;
        end;
      end
      else
      begin
        var JSON := TJSONObject.ParseJSONValue(TFile.ReadAllText(Frame.EditImport.Text, TEncoding.UTF8));
        if Assigned(JSON) then
        try
          if JSON is TJSONObject then
          begin
            try
              LoadFromJson(TJSONObject(JSON))
            except
              on E: Exception do
                ShowError('Unable to import chat: ' + E.Message);
            end;
          end
          else
            ShowError('The import must contain a chat object.');
        finally
          JSON.Free;
        end;
      end;
    end);
end;

procedure TFrameChat.ButtonImageClick(Sender: TObject);
begin
  IsImageMode := not IsImageMode;
end;

procedure TFrameChat.ButtonRetryClick(Sender: TObject);
begin
  if Assigned(FLastRequest) then
    FLastRequest;
end;

procedure TFrameChat.SendRequestImage;
begin
  if SendingBlocked then
    Exit;
  var Prompt := MemoQuery.Text;
  if Prompt.IsEmpty then
    Exit;
  MemoQuery.Text := '';
  NewMessage(Prompt, TMessageKind.User, False);
  RequestImage(Prompt);
end;

procedure TFrameChat.RequestImage(const Prompt: string);
begin
  var Client := RequestAPI;
  var ChatKey := FChatId;
  var Cancellation: IRequestCancellation := TRequestCancellation.Create;
  RunRequest(
    function: TObject
    begin
      Client.API.Cancellation := Cancellation;
      Result := Client.Image.Create(
        procedure(Params: TImageCreateParams)
        begin
          Params.Prompt(Prompt);
          Params.ResponseFormat(TImageResponseFormat.Url);
          Params.Quality(TImageQuality.Standard);
          Params.Model('dall-e-3');
          Params.Size(TImageSize.s1024x1024);
          Params.User(ChatKey);
        end);
    end,
    procedure(Response: TObject)
    begin
      AppendMessages(TImageGenerations(Response));
    end,
    procedure
    begin
      RequestImage(Prompt);
    end,
    procedure
    begin
      Cancellation.Cancel;
    end);
end;

procedure TFrameChat.SendRequestPrompt;
begin
  if SendingBlocked then
    Exit;
  var Prompt := MemoQuery.Text.Trim([' ', #13, #10]);
  var Files := FDraftAttachments;
  if Prompt.IsEmpty and (Length(Files) = 0) then
    Exit;
  FDraftAttachments := nil;
  UpdateDraftAttachments;
  MemoQuery.Text := '';
  FAutomaticToolUsed := False;
  NewMessage(Prompt, TMessageKind.User, True, False, False, Files);
  if (Length(Files) > 0) or
    (not Prompt.StartsWith('/system ') and not Prompt.StartsWith('/assistant ') and not Prompt.StartsWith('/user ')) then
    RequestPrompt;
end;

function TFrameChat.GetFuncs: TArray<IChatFunction>;
begin
  if Assigned(FOnNeedFuncList) and FUseFunctions then
    FOnNeedFuncList(Self, Result)
  else
    Result := [];
end;

function CreateTools(Funcs: TArray<IChatFunction>): TArray<TChatToolParam>;
begin
  for var Item in Funcs do
    Result := Result + [TChatToolFunctionParam.Create(Item)];
end;

function TFrameChat.RequestAPI: IOpenAI;
begin
  Result := SnapshotOpenAI(API);
end;

procedure TFrameChat.RunRequest(const Work: TFunc<TObject>; const Complete: TProc<TObject>; const Retry: TProc; const Cancel: TProc; const OnFailure: TProc<string>);
begin
  if FIsTyping or not FLifetimeState.Active then
    Exit;

  SetTyping(True);
  ScrollDown;
  LastRequest := nil;
  FCancelRequest := Cancel;
  var KeepAlive := FLifetime;
  var Life := FLifetimeState;
  TTask.Run(
    procedure
    begin
      var Response: TObject := nil;
      var ErrorText := '';
      try
        Response := Work();
      except
        on E: Exception do
        begin
          ErrorText := E.Message;
          if E is ENetHTTPClientException then
            ErrorText := ErrorText + sLineBreak + ErrorHintTimeout;
        end;
      end;

      TThread.ForceQueue(nil,
        procedure
        begin
          try
            if (KeepAlive = nil) or not Life.Active then
              Exit;
            FCancelRequest := nil;
            SetTyping(False);
            if not ErrorText.IsEmpty then
            begin
              if Assigned(OnFailure) then
                OnFailure(ErrorText)
              else
              begin
                ShowError(ErrorText);
                LastRequest := Retry;
              end;
            end
            else if Response <> nil then
              Complete(Response);
          finally
            Response.Free;
          end;
        end);
    end);
end;

procedure TFrameChat.InvalidateRequests;
begin
  if TimerStream <> nil then
    TimerStream.Enabled := False;
  FStreamText := nil;
  if FLifetimeState <> nil then
    FLifetimeState.Active := False;
  if Assigned(FCancelRequest) then
    FCancelRequest();
  FCancelRequest := nil;
end;

function TFrameChat.SendingBlocked: Boolean;
begin
  Result := FIsTyping or (Length(FPendingCalls) > 0);
end;

procedure MergeToolDelta(Message: TChatMessage; const Delta: TChatToolCall);
begin
  var Calls := Message.ToolCalls;
  var Index := 0;
  while (Index < Length(Calls)) and (Calls[Index].Index < Delta.Index) do
    Inc(Index);
  if (Index = Length(Calls)) or (Calls[Index].Index <> Delta.Index) then
  begin
    SetLength(Calls, Length(Calls) + 1);
    for var I := High(Calls) downto Index + 1 do
      Calls[I] := Calls[I - 1];
    Calls[Index] := TChatToolCall.Create;
    Calls[Index].Index := Delta.Index;
    Message.ToolCalls := Calls;
  end;

  var Call := Calls[Index];
  Call.Id := Call.Id + Delta.Id;
  if not Delta.&Type.IsEmpty then
    Call.&Type := Delta.&Type;
  if Delta.&Function <> nil then
  begin
    if Call.&Function = nil then
      Call.&Function := TChatFunctionCall.Create;
    Call.&Function.Name := Call.&Function.Name + Delta.&Function.Name;
    Call.&Function.Arguments := Call.&Function.Arguments + Delta.&Function.Arguments;
  end;
end;

procedure MergeChatDelta(Message, Delta: TChatMessage);
begin
  if Delta.FunctionCall <> nil then
  begin
    if Message.FunctionCall = nil then
      Message.FunctionCall := TChatFunctionCall.Create;
    Message.FunctionCall.Name := Message.FunctionCall.Name + Delta.FunctionCall.Name;
    Message.FunctionCall.Arguments := Message.FunctionCall.Arguments + Delta.FunctionCall.Arguments;
  end;
  for var Tool in Delta.ToolCalls do
    if Tool <> nil then
      MergeToolDelta(Message, Tool);
end;

procedure TFrameChat.FlushPromptText;
begin
  if FStreamText = nil then
    Exit;
  var Delta := FStreamText.Take;
  if Delta.IsEmpty then
    Exit;

  var Follow := IsFollowingChat;
  if FStreamMessage = nil then
  begin
    TimerTyping.Enabled := False;
    LayoutTyping.Visible := False;
    FStreamMessage := NewMessage('', TMessageKind.Assistant, False, False, True);
  end;
  FStreamMessage.AppendStreamText(Delta);
  if Follow then
    ScrollDown;
end;

procedure TFrameChat.TimerStreamTimer(Sender: TObject);
begin
  FlushPromptText;
end;

procedure TFrameChat.FinishPrompt(Choice: TChatChoice; const ErrorText: string);
begin
  TimerStream.Enabled := False;
  if ErrorText.IsEmpty then
    FlushPromptText;
  var Frame := FStreamMessage;
  var Follow := IsFollowingChat;
  FStreamMessage := nil;
  FStreamText := nil;

  var Failure := ErrorText;
  if Failure.IsEmpty and (Frame = nil) and (Choice.Message.FunctionCall = nil) and
    (Length(Choice.Message.ToolCalls) = 0) and
    not (Choice.FinishReason in [TFinishReason.ToolCalls, TFinishReason.FunctionCall]) then
    Failure := 'The provider returned no chat text.';

  if not Failure.IsEmpty then
  begin
    if Frame = nil then
      ShowError(Failure)
    else
    begin
      Frame.MessageRole := TMessageKind.Error;
      Frame.IsError := True;
      Frame.FinishStreamText(Failure);
    end;
    LastRequest := RequestPrompt;
    if Follow then
      ScrollDown;
    Exit;
  end;

  var Message := Choice.Message;
  var Legacy := (Choice.FinishReason = TFinishReason.FunctionCall) or
    ((Message.FunctionCall <> nil) and (Length(Message.ToolCalls) = 0));
  var HasTools := Legacy or (Length(Message.ToolCalls) > 0) or (Choice.FinishReason = TFinishReason.ToolCalls);
  var ToolsComplete := HasTools and not (Choice.FinishReason in [TFinishReason.Length, TFinishReason.ContentFilter]);
  if Frame <> nil then
  begin
    Message.Content := Frame.Text;
    Frame.FinishStreamText(Message.Content);
    if not ToolsComplete then
      FBuffer.New(TMessageRole.Assistant, Message.Content, Frame.Id);
    DoOnUpdateChatItems;
  end;
  if ToolsComplete then
    OfferTools(Message, Legacy)
  else if HasTools then
    ShowError('The provider returned an incomplete function call.');
  if Follow then
    ScrollDown;
end;

procedure TFrameChat.RequestPrompt;
begin
  if SendingBlocked or not FLifetimeState.Active then
    Exit;
  var Client := RequestAPI;
  var Messages := FBuffer.ToArray;
  var Files: TArray<TChatAttachments>;
  SetLength(Files, Length(Messages));
  for var Index := 0 to High(Messages) do
    FMessageAttachments.TryGetValue(Messages[Index].Tag, Files[Index]);
  var Folder := AttachmentsFolder;
  var Funcs := GetFuncs;
  var ChatKey := FChatId;
  var SelectedModel := Model;
  if SelectedModel.IsEmpty then
    SelectedModel := 'gpt-3.5-turbo';
  var Presence := PresencePenalty;
  var Frequency := FrequencyPenalty;
  var Heat := Temperature;
  var Sampling := TopP;
  var OutputLimit := MaxTokensQuery;
  var Cancellation: IRequestCancellation := TRequestCancellation.Create;
  var Progress: IChatStreamText := TChatStreamText.Create;
  FStreamFollowPosition := -1;
  FStreamText := Progress;
  TimerStream.Enabled := True;
  RunRequest(
    function: TObject
    begin
      var Reply := TChatChoice.Create;
      try
        Reply.Message := TChatMessage.Create;
        Reply.FinishReason := TFinishReason.Null;
        Client.API.Cancellation := Cancellation;
        if not Client.Chat.CreateStream(
          procedure(Params: TChatParams)
          begin
            Params.Model(SelectedModel);
            Params.Delete('reasoning_effort');
            AddChatAttachments(Params, Messages, Files, Folder);
            if Presence <> 0 then
              Params.PresencePenalty(Presence);
            if Frequency <> 0 then
              Params.FrequencyPenalty(Frequency);
            if OutputLimit > 0 then
              Params.MaxCompletionTokens(OutputLimit);
            if Heat <> 1 then
              Params.Temperature(Heat);
            if (Sampling >= 0) and (Sampling < 1) then
              Params.TopP(Sampling);
            if Length(Funcs) > 0 then
            begin
              Params.Tools(CreateTools(Funcs));
              Params.ToolChoice(TChatToolChoiceParam.Auto);
            end;
            Params.User(ChatKey);
          end,
          procedure(var Chunk: TChat; IsDone: Boolean; var Cancel: Boolean)
          begin
            if IsDone or (Chunk = nil) then
              Exit;
            for var Choice in Chunk.Choices do
              if (Choice <> nil) and (Choice.Index = 0) then
              begin
                if Choice.FinishReason <> TFinishReason.Null then
                  Reply.FinishReason := Choice.FinishReason;
                var Delta := Choice.Delta;
                if Delta = nil then
                  Delta := Choice.Message;
                if Delta <> nil then
                begin
                  Progress.Append(Delta.Content);
                  Progress.Append(Delta.Refusal);
                  MergeChatDelta(Reply.Message, Delta);
                end;
              end;
          end) then
          raise Exception.Create('The response stream was interrupted.');
        Result := Reply;
        Reply := nil;
      finally
        Reply.Free;
      end;
    end,
    procedure(Response: TObject)
    begin
      FinishPrompt(TChatChoice(Response), '');
    end,
        nil,
    procedure
    begin
      Cancellation.Cancel;
    end,
    procedure(ErrorText: string)
    begin
      FinishPrompt(nil, ErrorText);
    end);
end;

procedure TFrameChat.ButtonScrollDownClick(Sender: TObject);
begin
  ScrollDown(FStreamText = nil);
end;

procedure TFrameChat.StopRecording;
begin
  LayoutAudioRecording.Visible := False;
  MemoQuery.Visible := True;
  PathStopRecord.Visible := False;
  PathAudio.Visible := True;
  TimerCheckRecording.Enabled := False;
end;

procedure TFrameChat.StartRecording;
begin
  FAudioRecord.StartRecord(GenerateAudioFileName);
end;

procedure TFrameChat.ButtonSendClick(Sender: TObject);
begin
  if FAudioRecord.IsAvailableDevice then
  begin
    if FAudioRecord.IsMicrophoneRecording then
    begin
      FAudioRecord.StopRecord;
      Exit;
    end;
  end;
  if MemoQuery.Text.IsEmpty and (Length(FDraftAttachments) = 0) and FAudioRecord.IsAvailableDevice then
    StartRecording
  else
    SendText;
end;

procedure TFrameChat.SendText;
begin
  if IsImageMode then
    SendRequestImage
  else
    SendRequestPrompt;
end;

procedure TFrameChat.ClearChat;
begin
  LayoutTyping.Parent := nil;
  LayoutWelcome.Parent := nil;
  while VertScrollBoxChat.Content.ControlsCount > 0 do
    VertScrollBoxChat.Content.Controls[0].Free;
  LayoutTyping.Parent := VertScrollBoxChat;
  LayoutWelcome.Parent := VertScrollBoxChat;
  DoOnUpdateChatItems;
end;

procedure TFrameChat.FOnStartRecord(Sender: TObject);
begin
  FRecordingStartTime := Now;
  TimerCheckRecording.Enabled := True;
  LabelRecordingTime.Text := '';
  LayoutAudioRecording.Visible := True;
  MemoQuery.Visible := False;
  PathStopRecord.Visible := True;
  PathAudio.Visible := False;
end;

constructor TFrameChat.Create(AOwner: TComponent);
begin
  inherited;
  FIsFirstMessage := True;
  LastRequest := nil;
  FAudioRecord := TAudioRecord.Create(Self);
  FAudioRecord.OnStartRecord := FOnStartRecord;
  FBuffer := TChatHistory.Create;
  FMessageAttachments := TDictionary<string, TChatAttachments>.Create;
  FBuffer.OnCalcContentTokens := EstimateTokens;
  FBuffer.MaxTokensForQuery := MAX_TOKENS;
  FBuffer.MaxTokensOfModel := MODEL_TOKENS_LIMIT;
  FBuffer.AutoTrim := False;
  FLifetimeState := TChatLifetime.Create;
  FLifetime := FLifetimeState;
  FLifetimeState.Active := True;
  TopP := 1;
  Temperature := 0.2;
  Name := '';
  VertScrollBoxChat.AniCalculations.Animation := True;
  //VertScrollBoxChat.AniCalculations.Interval := 1;
  VertScrollBoxChat.AniCalculations.Averaging := True;
  {$IFDEF MOBILE}
  VertScrollBoxChat.AniCalculations.BoundsAnimation := True;
  {$ENDIF}

  MemoQuery.ScrollAnimation := TBehaviorBoolean.True;
  PathStopRecord.Visible := False;
  PathAudio.Visible := False;
  PathSend.Visible := True;
  LayoutAudioRecording.Visible := False;

  {$IFDEF MOBILE}
  ButtonExample1.OnClick := nil;
  ButtonExample2.OnClick := nil;
  ButtonExample3.OnClick := nil;
  //(MemoQuery.Presentation as TStyledMemo).NeedSelectorPoints := True;
  ButtonExportImport.Visible := False;
  {$ENDIF}

  SetTyping(False);
  ClearChat;
  IsImageMode := False;
  MemoQueryChange(nil);
  MemoQuery.ApplyStyleLookup;
end;

destructor TFrameChat.Destroy;
begin
  InvalidateRequests;
  FMenuItem := nil;
  FMessageAttachments.Free;
  FBuffer.Free;
  inherited;
end;

procedure TFrameChat.Release;
begin
  InvalidateRequests;
  if (Root <> nil) and (Root.Captured <> nil) and IsChild(Root.Captured.GetObject) then
    Root.Captured := nil;
  FOnChanged := nil;
  FOnTitleChanged := nil;
  FOnNeedFuncList := nil;
  inherited;
end;

procedure TFrameChat.EstimateTokens(Sender: TObject; const Content: string; var TokenCount: Int64);
begin
  // An estimate for an explicitly configured context limit.
  TokenCount := (TEncoding.UTF8.GetByteCount(Content) + 3) div 4 + 4;
end;

procedure TFrameChat.MarkChanged;
begin
  if not FLoading and Assigned(FOnChanged) then
    FOnChanged(Self);
end;

procedure TFrameChat.DoOnUpdateChatItems;
begin
  ButtonContinue.Visible := FBuffer.Count > 0;
  MarkChanged;
end;

procedure TFrameChat.FlowLayoutWelcomeResize(Sender: TObject);
begin
  var W: Single := 0;
  case Mode of
    TWindowMode.Compact:
      W := FlowLayoutWelcome.Width;
    TWindowMode.Full:
      W := Trunc(FlowLayoutWelcome.Width / FlowLayoutWelcome.ControlsCount);
  end;
  for var Control in FlowLayoutWelcome.Controls do
    Control.Width := W;

  var B: Single := 0;
  for var Control in LayoutExampleTitle.Controls do
    B := Max(B, Control.Position.Y + Control.Height + Control.Margins.Bottom);
  if LayoutExampleTitle.Height <> B then
    LayoutExampleTitle.Height := B;

  B := 0;
  for var Control in LayoutCapabilitiesTitle.Controls do
    B := Max(B, Control.Position.Y + Control.Height + Control.Margins.Bottom);
  if LayoutCapabilitiesTitle.Height <> B then
    LayoutCapabilitiesTitle.Height := B;

  B := 0;
  for var Control in LayoutLimitationsTitle.Controls do
    B := Max(B, Control.Position.Y + Control.Height + Control.Margins.Bottom);
  if LayoutLimitationsTitle.Height <> B then
    LayoutLimitationsTitle.Height := B;

  B := 0;
  for var Control in FlowLayoutWelcome.Controls do
    B := Max(B, Control.Position.Y + Control.Height);

  B := B + FlowLayoutWelcome.Position.Y;
  if LayoutWelcome.Height <> B then
    LayoutWelcome.Height := B;
end;

procedure TFrameChat.LayoutSendResize(Sender: TObject);
begin
  LayoutQuery.Width := EnsureRange(LayoutSend.Width - 48, 0, 768);
  VertScrollBoxChat.Padding.Bottom := LayoutSend.Height + LayoutButtom.Height + 20;
end;

procedure TFrameChat.LayoutTypingResize(Sender: TObject);
begin
  LayoutTypingContent.Width := Min(LayoutTyping.Width - (LayoutTyping.Padding.Left + LayoutTyping.Padding.Right), MaxMessageWidth);
end;

procedure TFrameChat.LayoutWelcomeResize(Sender: TObject);
begin
  FlowLayoutWelcome.Width := Min(720, LayoutWelcome.Width);
end;

procedure TFrameChat.MemoQueryChange(Sender: TObject);
begin
  if FUpdatingComposer then
    Exit;
  FUpdatingComposer := True;
  try
    if Sender = MemoQuery then
      MarkChanged;
    LabelSendTip.Visible := MemoQuery.Text.IsEmpty;

    var FixedHeight := LayoutSend.Padding.Top + LayoutSend.Padding.Bottom +
      LayoutQuery.Padding.Top + LayoutQuery.Padding.Bottom + MemoQuery.Margins.Top + MemoQuery.Margins.Bottom;
    if LayoutAttachments.Visible then
      FixedHeight := FixedHeight + LayoutAttachments.Height + LayoutAttachments.Margins.Top + LayoutAttachments.Margins.Bottom;
    var TextHeight: Single := 26;
    if not LabelSendTip.Visible then
      TextHeight := Max(TextHeight, Ceil(MemoQuery.ContentBounds.Height));
    var MaxMemoHeight := Max(Single(26), 400 - FixedHeight);
    MemoQuery.Height := Min(TextHeight, MaxMemoHeight);
    LayoutSend.Height := Max(LayoutSend.TagFloat, FixedHeight + MemoQuery.Height);
    MemoQuery.ShowScrollBars := TextHeight > MaxMemoHeight;

    {$IFDEF MOBILE}
    LayoutChatSettings.Visible := LabelSendTip.Visible;
    if LabelSendTip.Visible then
      RectangleMemoBG.Margins.Left := 15
    else
      RectangleMemoBG.Margins.Left := -11;
    {$ENDIF}

    UpdateSendControls;
  finally
    FUpdatingComposer := False;
  end;
end;

procedure TFrameChat.MemoQueryEnter(Sender: TObject);
begin
  MemoQuery.PrepareForPaint;
end;

procedure TFrameChat.UpdateSendControls;
begin
  var HasAttachments := Length(FDraftAttachments) > 0;
  PathAudio.Visible := FAudioRecord.IsAvailableDevice and LabelSendTip.Visible and not HasAttachments;
  PathSend.Visible := not PathAudio.Visible;
  ButtonAudio.Visible := MemoQuery.Text.IsEmpty and not HasAttachments;
  ButtonAttachFiles.Visible := not IsImageMode;
  ButtonImage.Enabled := not HasAttachments;
  ButtonAudio.Position.X := 0;
  var i := 0;
  for var Control in LayoutSendCommons.Controls do
    if Control.IsVisible then
      Inc(i);
  LayoutSendControls.Width := LayoutSendCommons.Height * i;
  LayoutSendCommons.RecalcSize;
end;

procedure TFrameChat.MemoQueryKeyDown(Sender: TObject; var Key: Word; var KeyChar: Char; Shift: TShiftState);
begin
  if Manager.SendByEnter then
  begin
    if (Key = vkReturn) and not ((ssCtrl in Shift) or (ssShift in Shift)) then
    begin
      Key := 0;
      KeyChar := #0;
      SendText;
    end;
  end
  else
  begin
    if (Key = vkReturn) and (ssCtrl in Shift) then
    begin
      Key := 0;
      KeyChar := #0;
      SendText;
    end;
  end;
  MemoQueryChange(Sender);
end;

procedure TFrameChat.MemoQueryKeyUp(Sender: TObject; var Key: Word; var KeyChar: Char; Shift: TShiftState);
begin
  MemoQueryChange(Sender);
end;

procedure TFrameChat.MemoQueryViewportPositionChange(Sender: TObject; const OldViewportPosition, NewViewportPosition: TPointF; const ContentSizeChanged: Boolean);
begin
  MemoQueryChange(Sender);
end;

procedure TFrameChat.VertScrollBoxChatViewportPositionChange(Sender: TObject; const OldViewportPosition, NewViewportPosition: TPointF; const ContentSizeChanged: Boolean);
begin
  VertScrollBoxChat.FViewPositionY := NewViewportPosition.Y;
  LayoutScrollDown.Visible := NewViewportPosition.Y < BottomScrollPosition - 100;
  if (FStreamText <> nil) and
    not SameValue(NewViewportPosition.Y, FStreamFollowPosition, 2) then
    FStreamFollowPosition := -1;
end;

procedure TFrameChat.ChatToUp;
begin
  if not Assigned(FMenuItem) then
    Exit;
  FMenuItem.Index := 0;
  FMenuItem.IsSelected := True;
end;

function TFrameChat.NewMessage(const Text: string; Role: TMessageKind; UseBuffer: Boolean; IsAudio, Streaming: Boolean; const Files: TChatAttachments): TFrameMessage;
begin
  ChatToUp;
  if (Role = TMessageKind.User) and IsFirstMessage then
  begin
    IsFirstMessage := False;
    if Text.IsEmpty and (Length(Files) > 0) then
      Title := Files[0].Name
    else
      Title := Text;
  end;

  var AppendText := Text;
  var MessageTag := TGUID.NewGuid.ToString;
  if (Role = TMessageKind.User) and (Length(Files) > 0) then
  begin
    FMessageAttachments.Add(MessageTag, Files);
    FBuffer.New(TMessageRole.User, AppendText, MessageTag);
  end
  else if UseBuffer then
  begin
    if Role = TMessageKind.User then
    begin
      if AppendText.StartsWith('/system ') then
      begin
        AppendText := AppendText.Replace('/system ', '', []);
        FBuffer.New(TMessageRole.System, AppendText, MessageTag);
        Role := TMessageKind.System;
      end
      else if AppendText.StartsWith('/user ') then
      begin
        AppendText := AppendText.Replace('/user ', '', []);
        FBuffer.New(TMessageRole.User, AppendText, MessageTag);
        Role := TMessageKind.User;
      end
      else if AppendText.StartsWith('/assistant ') then
      begin
        AppendText := AppendText.Replace('/assistant ', '', []);
        FBuffer.New(TMessageRole.Assistant, AppendText, MessageTag);
        Role := TMessageKind.Assistant;
      end
      else
      begin
        FBuffer.New(TMessageRole.User, AppendText, MessageTag);
      end;
    end
    else
    begin
      AppendText := AppendText;
      FBuffer.New(TMessageRole.Assistant, AppendText, MessageTag);
    end;
  end;
  LayoutWelcome.Visible := False;
  Result := TFrameMessage.Create(VertScrollBoxChat);
  Result.Position.Y := VertScrollBoxChat.ContentBounds.Height;
  Result.Parent := VertScrollBoxChat;
  Result.Align := TAlignLayout.MostTop;
  Result.Id := MessageTag;
  Result.MessageRole := Role;
  Result.IsAudio := IsAudio;
  Result.Text := AppendText;
  if Length(Files) > 0 then
    Result.AttachmentNames := AttachmentNames(Files);
  Result.OnDelete := FOnMessageDelete;
  Result.OnTextUpdated := FOnMessageTextUpdated;
  Result.SetMode(FMode);
  Result.UpdateContentSize;
  if not Streaming then
  begin
    Result.StartAnimate;
    DoOnUpdateChatItems;
  end;
end;

procedure TFrameChat.SetAPI(const Value: IOpenAI);
begin
  FAPI := Value;
end;

procedure TFrameChat.SetAutoExecFuncs(const Value: Boolean);
begin
  FAutoExecFuncs := Value;
  MarkChanged;
end;

procedure TFrameChat.SetChatId(const Value: string);
begin
  FChatId := Value;
end;

procedure TFrameChat.SetFrequencyPenalty(const Value: Single);
begin
  FFrequencyPenalty := Value;
  MarkChanged;
end;

procedure TFrameChat.SetIsImageMode(const Value: Boolean);
begin
  FIsImageMode := Value and (Length(FDraftAttachments) = 0);
  MarkChanged;
  UpdateSendControls;
  if FIsImageMode then
  begin
    PathImage.Fill.Color := $FFDDDDE4;
    RectangleImageMode.Visible := True;
  end
  else
  begin
    PathImage.Fill.Color := $FFACACBE;
    RectangleImageMode.Visible := False;
  end;
end;

procedure TFrameChat.SetLastRequest(const Value: TProc);
begin
  FLastRequest := Value;
  ButtonRetry.Visible := Assigned(FLastRequest);
end;

procedure TFrameChat.SetMaxTokens(const Value: Integer);
begin
  FMaxTokens := Value;
  FBuffer.MaxTokensOfModel := FMaxTokens;
  FBuffer.AutoTrim := FMaxTokens > 0;
  MarkChanged;
end;

procedure TFrameChat.SetMaxTokensQuery(const Value: Integer);
begin
  FMaxTokensQuery := Value;
  FBuffer.MaxTokensForQuery := FMaxTokensQuery;
  MarkChanged;
end;

procedure TFrameChat.SetMenuItem(const Value: TListBoxItem);
begin
  FMenuItem := Value;
end;

procedure TFrameChat.SetMode(const Value: TWindowMode);
begin
  FMode := Value;
  for var Control in Controls do
    if Control is TFrameOveraly then
    begin
      var Frame := Control as TFrameOveraly;
      Frame.Mode := FMode;
    end;
  for var Control in VertScrollBoxChat do
    if Control is TFrameMessage then
    begin
      var Frame := Control as TFrameMessage;
      Frame.SetMode(FMode);
    end;

  case FMode of
    TWindowMode.Compact:
      begin
        {$IFNDEF MOBILE}
        LayoutSend.Margins.Right := 11;
        {$ELSE}
        LayoutSend.Margins.Right := 0;
        {$ENDIF}
        LabelWelcomeTitle.Margins.Top := 20;
        LayoutSend.TagFloat := 100;
        LayoutSend.Height := 100;
        LayoutButtom.Margins.Bottom := 0;
        LineBorder.Visible := True;
        PathExaCompact.Visible := True;
        PathExaFull.Visible := False;
        PathCapCompact.Visible := True;
        PathCapFull.Visible := False;
        PathLimCompact.Visible := True;
        PathLimFull.Visible := False;
        LayoutSend.Padding.Rect := TRectF.Create(0, 10, 0, 40);
        RectangleSendBG.Fill.Kind := TBrushKind.Solid;
        RectangleSendBG.Fill.Color := $FF343541;
        ButtonExportImport.Width := ButtonExportImport.Height;
      end;
    TWindowMode.Full:
      begin
        {$IFNDEF MOBILE}
        LayoutSend.Margins.Right := 11;
        {$ELSE}
        LayoutSend.Margins.Right := 0;
        {$ENDIF}
        LabelWelcomeTitle.Margins.Top := 188;
        LayoutSend.TagFloat := 170;
        LayoutButtom.Margins.Bottom := -70;
        LayoutSend.Height := 170;
        LineBorder.Visible := False;
        PathExaCompact.Visible := False;
        PathExaFull.Visible := True;
        PathCapCompact.Visible := False;
        PathCapFull.Visible := True;
        PathLimCompact.Visible := False;
        PathLimFull.Visible := True;
        LayoutSend.Padding.Rect := TRectF.Create(0, 80, 0, 40);
        RectangleSendBG.Fill.Kind := TBrushKind.Gradient;
        ButtonExportImport.Width := 165;
      end;
  end;
  MemoQueryChange(nil);
  FlowLayoutWelcomeResize(nil);
end;

procedure TFrameChat.SetModel(const Value: string);
begin
  FModel := Value;
  MarkChanged;
end;

procedure TFrameChat.SetOnNeedFuncList(const Value: TOnNeedFuncList);
begin
  FOnNeedFuncList := Value;
end;

procedure TFrameChat.SetOnTitleChanged(const Value: TNotifyEvent);
begin
  FOnTitleChanged := Value;
end;

procedure TFrameChat.SetPresencePenalty(const Value: Single);
begin
  FPresencePenalty := Value;
  MarkChanged;
end;

procedure TFrameChat.SetTemperature(const Value: Single);
begin
  FTemperature := Value;
  MarkChanged;
end;

procedure TFrameChat.SetTitle(const Value: string);
begin
  FTitle := Value.Replace(#10, '').Replace(#13, '').Replace('&', '').Substring(0, 50);
  if Assigned(FOnTitleChanged) then
    FOnTitleChanged(Self);
  MarkChanged;
end;

procedure TFrameChat.SetTopP(const Value: Single);
begin
  FTopP := Value;
  MarkChanged;
end;

procedure TFrameChat.SetTyping(const Value: Boolean);
begin
  FIsTyping := Value;
  ButtonSend.Enabled := not Value;
  TimerTyping.Enabled := Value;
  LayoutTyping.Visible := Value;
  FlowLayoutActions.Enabled := not Value;
  if LayoutTyping.Visible then
  begin
    LayoutTyping.Margins.Top := 40;
    LayoutTyping.Opacity := 0;
    TAnimator.AnimateFloat(LayoutTyping, 'Margins.Top', 0);
    TAnimator.AnimateFloat(LayoutTyping, 'Opacity', 1);
  end;
  LabelTyping.Visible := Value;
  LabelTyping.Position.X := 0;
  UpdateSendControls;
end;

procedure TFrameChat.SetUseFunctions(const Value: Boolean);
begin
  FUseFunctions := Value;
  MarkChanged;
end;

procedure TFrameChat.TimerCheckRecordingTimer(Sender: TObject);
begin
  if FAudioRecord.IsMicrophoneRecording then
  begin
    LabelRecordingTime.Text := HumanTime(SecondsToTime(SecondsBetween(Now, FRecordingStartTime)));
  end
  else
  begin
    StopRecording;
  end;
end;

procedure TFrameChat.TimerTypingTimer(Sender: TObject);
begin
  RectangleIndicate.Visible := not RectangleIndicate.Visible;
  if LabelTyping.Text.Length > 2 then
    LabelTyping.Text := '.'
  else
    LabelTyping.Text := LabelTyping.Text + '.';
end;

{ TButton }

procedure TButton.SetBounds(X, Y, AWidth, AHeight: Single);
begin
  inherited;
  if Assigned(Canvas) and (Tag = 1) then
  begin
    var H := TRectF.Create(0, 0, Width - 20, 10000);
    Canvas.Font.Size := Font.Size;
    Canvas.MeasureText(H, Text, WordWrap, [], TextAlign, VertTextAlign);
    if AHeight <> H.Height + 24 then
      Height := H.Height + 24;
  end;
end;

{ TLabel }

procedure TLabel.SetBounds(X, Y, AWidth, AHeight: Single);
begin
  inherited;
  if Assigned(Canvas) and (Tag = 1) then
  begin
    var H := TRectF.Create(0, 0, Width - 20, 10000);
    Canvas.Font.Size := Font.Size;
    Canvas.MeasureText(H, Text, WordWrap, [], TextAlign, VertTextAlign);
    if AHeight <> H.Height + 24 then
      Height := H.Height + 24;
  end;
end;

{ TVertScrollBox }

function TVertScrollBox.CreateAniCalculations: TScrollCalculations;
begin
  Result := TFixedScrollCalculations.Create(Self);
end;

procedure TVertScrollBox.SetViewPositionY(const Value: Single);
begin
  FViewPositionY := Value;
  ViewportPosition := TPointF.Create(ViewportPosition.X, FViewPositionY);
end;

{ TMemo }

procedure TMemo.SetViewPos(const Value: Single);
begin
  FViewPos := Value;
  ViewportPosition := TPointF.Create(ViewportPosition.X, Value);
end;

{ TFixedScrollCalculations }

type
  TControlHook = class(TControl)
  end;

procedure TFixedScrollCalculations.DoChanged;
begin
  //inherited .DoChanged;
  TControlHook(ScrollBox).FDisableAlign := True;
  try
    inherited;
  finally
    TControlHook(ScrollBox).FDisableAlign := False;
  end;
end;

end.


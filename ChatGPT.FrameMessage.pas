unit ChatGPT.FrameMessage;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.JSON,
  FMX.Types, FMX.Graphics, FMX.Controls, FMX.Forms, FMX.StdCtrls, FMX.Objects,
  FMX.Layouts, FMX.Menus, Markdown4D.Fmx.Viewer, ChatGPT.Classes,
  FMX.Controls.Presentation;

{$SCOPEDENUMS ON}

type
  TFrameMessage = class(TFrame)
    RectangleBG: TRectangle;
    LayoutInfo: TLayout;
    RectangleUser: TRectangle;
    Path1: TPath;
    RectangleBot: TRectangle;
    Path2: TPath;
    LayoutContent: TLayout;
    LayoutContentText: TLayout;
    LayoutMarkdown: TLayout;
    LayoutSvgPreviews: TLayout;
    LayoutAudio: TLayout;
    RectangleAudio: TRectangle;
    Path3: TPath;
    FlowLayoutImages: TFlowLayout;
    LayoutClient: TLayout;
    LayoutActions: TLayout;
    ButtonCopy: TButton;
    PathCopy: TPath;
    LayoutCompact: TLayout;
    ButtonCopyCompact: TButton;
    Path5: TPath;
    RectangleAudioCompact: TRectangle;
    Path6: TPath;
    ButtonActions: TButton;
    Path4: TPath;
    RectangleSystem: TRectangle;
    Path7: TPath;
    ButtonDeleteCompact: TButton;
    Path8: TPath;
    PopupMenuActions: TPopupMenu;
    MenuItemDelete: TMenuItem;
    MenuItemEdit: TMenuItem;
    RectangleError: TRectangle;
    Path9: TPath;
    RectangleFunc: TRectangle;
    Path10: TPath;
    LayoutFunc: TLayout;
    ButtonExecuteFunc: TButton;
    LabelGPTFunc: TLabel;
    AniIndicatorFunc: TAniIndicator;
    LayoutFuncState: TLayout;
    PathSuccess: TPath;
    PathError: TPath;
    PathWait: TPath;
    ButtonEditCompact: TButton;
    Path11: TPath;
    procedure FrameResize(Sender: TObject);
    procedure ButtonCopyClick(Sender: TObject);
    procedure ButtonDeleteClick(Sender: TObject);
    procedure ButtonActionsClick(Sender: TObject);
    procedure ButtonExecuteFuncClick(Sender: TObject);
    procedure MenuItemEditClick(Sender: TObject);
  private
    FText: string;
    FAttachmentNames: TArray<string>;
    FMarkdownViewer: TMarkdownViewer;
    FIsError: Boolean;
    FIsAudio: Boolean;
    FImages: TArray<string>;
    FAllowImageDownloads: Boolean;
    FId: string;
    FMode: TWindowMode;
    FOnDelete: TNotifyEvent;
    FMessageRole: TMessageKind;
    FFuncName: string;
    FFuncArgs: string;
    FOnFuncExecute: TOnFuncExecute;
    FFuncState: TMessageFuncState;
    FOnTextUpdated: TOnTextUpdated;
    procedure SetText(const Value: string);
    procedure RenderText;
    procedure SetAttachmentNames(const Value: TArray<string>);
    procedure SetIsError(const Value: Boolean);
    procedure SetIsAudio(const Value: Boolean);
    procedure SetImages(const Value: TArray<string>);
    procedure SetId(const Value: string);
    procedure MarkdownMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; var Handled: Boolean);
    procedure MarkdownLinkClick(const Sender: TObject; const Url: string);
    procedure MarkdownResolveImage(const Sender: TObject; const Url: string; const Bitmap: TBitmap; var Handled: Boolean);
    procedure UpdateMarkdownColor;
    procedure UpdateSvgPreviews;
    procedure UpdateMode;
    procedure SetOnDelete(const Value: TNotifyEvent);
    procedure UpdateMessageRole;
    procedure SetMessageRole(const Value: TMessageKind);
    procedure SetFuncArgs(const Value: string);
    procedure SetFuncName(const Value: string);
    procedure SetOnFuncExecute(const Value: TOnFuncExecute);
    procedure AfterExecuteFunc(Result: Boolean; Error: string);
    procedure SetFuncState(const Value: TMessageFuncState);
    procedure UpdateBufferText(const Id, Text: string);
    procedure SetOnTextUpdated(const Value: TOnTextUpdated);
  public
    procedure AppendStreamText(const Delta: string);
    procedure FinishStreamText(const Value: string);
    procedure UpdateContentSize;
    property Id: string read FId write SetId;
    property Text: string read FText write SetText;
    property AttachmentNames: TArray<string> read FAttachmentNames write SetAttachmentNames;
    property Images: TArray<string> read FImages write SetImages;
    property AllowImageDownloads: Boolean read FAllowImageDownloads write FAllowImageDownloads;
    property IsAudio: Boolean read FIsAudio write SetIsAudio;
    property IsError: Boolean read FIsError write SetIsError;
    property MessageRole: TMessageKind read FMessageRole write SetMessageRole;
    property FuncName: string read FFuncName write SetFuncName;
    property FuncArgs: string read FFuncArgs write SetFuncArgs;
    property FuncState: TMessageFuncState read FFuncState write SetFuncState;
    procedure SetMode(const Value: TWindowMode);
    procedure StartAnimate;
    procedure ExecuteFunc;
    constructor Create(AOwner: TComponent); override;
    property OnDelete: TNotifyEvent read FOnDelete write SetOnDelete;
    property OnFuncExecute: TOnFuncExecute read FOnFuncExecute write SetOnFuncExecute;
    property OnTextUpdated: TOnTextUpdated read FOnTextUpdated write SetOnTextUpdated;
    function ToJsonObject: TJSONObject;
  end;

const
  ColorError = $FFEF4444;
  ColorUser = $FFECECF1;
  ColorBot = $FFD1D5E3;
  BGColorUser = $00FFFFFF;
  BGColorBot = $14FFFFFF;

implementation

uses
  System.Math, System.RegularExpressions, FMX.Platform, FMX.Ani,
  Markdown4D.Theme, ChatGPT.FrameImage, ChatGPT.FrameSVG, ChatGPT.FrameUIMessage,
  ChatGPT.TextEditor, ChatGPT.Manager;

{$R *.fmx}

type
  TChatMarkdownViewer = class(TMarkdownViewer)
  private
    FResizeQueued: Boolean;
    procedure UpdateMessageHeight;
  protected
    procedure DoExit; override;
    procedure Paint; override;
  public
    destructor Destroy; override;
  end;

destructor TChatMarkdownViewer.Destroy;
begin
  TThread.RemoveQueuedEvents(UpdateMessageHeight);
  inherited;
end;

procedure TChatMarkdownViewer.DoExit;
begin
  ClearSelection;
  inherited;
end;

procedure TChatMarkdownViewer.Paint;
begin
  inherited;
  // The viewer can finish reflow after Resize or after opening a disclosure.
  if not FResizeQueued and (Height <> ContentHeight) then
  begin
    FResizeQueued := True;
    TThread.ForceQueue(nil, UpdateMessageHeight);
  end;
end;

procedure TChatMarkdownViewer.UpdateMessageHeight;
begin
  FResizeQueued := False;
  TFrameMessage(Owner).UpdateContentSize;
end;

procedure TFrameMessage.UpdateContentSize;
begin
  if (FMarkdownViewer <> nil) and LayoutMarkdown.Visible then
    LayoutMarkdown.Height := FMarkdownViewer.ContentHeight;

  if FlowLayoutImages.Visible and (FlowLayoutImages.ControlsCount > 0) then
  begin
    var ItemW := Min(256, Max(Trunc(FlowLayoutImages.Width / FlowLayoutImages.ControlsCount), 48));
    if ItemW = 48 then
      ItemW := Trunc(FlowLayoutImages.Width / Max(1, Trunc(FlowLayoutImages.Width / 48)));
    var FH: Single := 0;
    for var Control in FlowLayoutImages.Controls do
    begin
      Control.Size.Size := TSizeF.Create(ItemW, ItemW);
      FH := Max(Control.Position.Y + Control.Height, FH);
    end;
    if FlowLayoutImages.Height <> FH then
      FlowLayoutImages.Height := FH;
  end;

  //Frames
  var H := LayoutClient.Padding.Top + LayoutClient.Padding.Bottom;
  for var Control in LayoutContentText.Controls do
    if Control.Visible then
      H := H + Control.Height + Control.Margins.Top + Control.Margins.Bottom;

  if LayoutCompact.Visible then
    H := Ceil(H + LayoutCompact.Height);
  H := Max(H, 64);
  if Height <> H then
    Height := H;
end;

procedure TFrameMessage.UpdateMode;
begin
  case FMode of
    TWindowMode.Compact:
      begin
        LayoutCompact.Visible := True;
        LayoutActions.Visible := False;
        LayoutAudio.Visible := False;
      end;
    TWindowMode.Full:
      begin
        LayoutCompact.Visible := False;
        LayoutAudio.Visible := FIsAudio;
        LayoutActions.Visible := True;
      end;
  end;
end;

procedure TFrameMessage.AfterExecuteFunc(Result: Boolean; Error: string);
begin
  LayoutFuncState.Hint := '';
  LayoutFuncState.HitTest := False;
  if Result then
    FuncState := TMessageFuncState.Success
  else
  begin
    FuncState := TMessageFuncState.Error;
    LayoutFuncState.Hint := Error;
    LayoutFuncState.HitTest := True;
  end;
end;

procedure TFrameMessage.ExecuteFunc;
begin
  if Assigned(FOnFuncExecute) then
  begin
    FuncState := TMessageFuncState.Executing;
    FOnFuncExecute(Self, FFuncName, FFuncArgs, AfterExecuteFunc);
  end;
end;

procedure TFrameMessage.ButtonExecuteFuncClick(Sender: TObject);
begin
  ExecuteFunc;
end;

procedure TFrameMessage.ButtonActionsClick(Sender: TObject);
begin
  PopupMenuActions.PopupComponent := ButtonActions;
  var Pt := Application.MainForm.ClientToScreen(ButtonActions.AbsoluteRect.TopLeft);
  PopupMenuActions.Popup(Pt.X, Pt.Y + ButtonActions.Height);
end;

procedure TFrameMessage.ButtonCopyClick(Sender: TObject);
begin
  var ClipBoard: IFMXClipboardService;
  if TPlatformServices.Current.SupportsPlatformService(IFMXClipboardService, ClipBoard) then
  begin
    if not Text.IsEmpty then
      ClipBoard.SetClipboard(Text)
    else if Length(Images) > 0 then
      ClipBoard.SetClipboard(string.Join(','#13#10, Images))
    else if not FFuncName.IsEmpty then
      ClipBoard.SetClipboard(FFuncName + #13#10 + FFuncArgs);
    ShowUIMessage('Coppied');
  end
  else
    ShowUIMessage('Clipboard error');
end;

procedure TFrameMessage.ButtonDeleteClick(Sender: TObject);
begin
  if not MenuItemDelete.Enabled then
    Exit;
  if Assigned(FOnDelete) then
    FOnDelete(Self);

  if (Root <> nil) and (Root.Captured <> nil) and IsChild(Root.Captured.GetObject) then
    Root.Captured := nil;
  FMarkdownViewer.OnLinkClick := nil;
  FMarkdownViewer.OnMouseWheel := nil;
  FMarkdownViewer.OnResolveImage := nil;
  Release;
end;

constructor TFrameMessage.Create(AOwner: TComponent);
begin
  inherited;
  Name := '';
  LayoutActions.Visible := False;
  IsAudio := False;
  FlowLayoutImages.Visible := False;
  MenuItemEdit.Enabled := False;
  ButtonEditCompact.Enabled := False;
  LayoutFunc.Visible := False;

  FMarkdownViewer := TChatMarkdownViewer.Create(Self);
  FMarkdownViewer.Name := 'ChatMarkdownViewerContent';
  FMarkdownViewer.Align := TAlignLayout.Client;
  FMarkdownViewer.Parent := LayoutMarkdown;
  FMarkdownViewer.ThemePreset := TMarkdownThemePreset.Dark;
  FMarkdownViewer.Theme.BackgroundColor := TAlphaColorRec.Null;
  FMarkdownViewer.Theme.ContentPadding := 0;
  FMarkdownViewer.AutoScroll := False;
  FMarkdownViewer.Images.AllowRemote := False;
  FMarkdownViewer.OnResolveImage := MarkdownResolveImage;
  FMarkdownViewer.OnLinkClick := MarkdownLinkClick;
  FMarkdownViewer.OnMouseWheel := MarkdownMouseWheel;
  UpdateMarkdownColor;
end;

procedure TFrameMessage.StartAnimate;
begin
  LayoutClient.Margins.Top := 50;
  LayoutClient.Opacity := 0;
  TAnimator.AnimateFloat(LayoutClient, 'Margins.Top', 0);
  TAnimator.AnimateFloat(LayoutClient, 'Opacity', 1);
end;

function TFrameMessage.ToJsonObject: TJSONObject;
begin
  Result := TJSONObject.Create;
  try
    Result.AddPair('id', FId);
    Result.AddPair('role', FMessageRole.ToString);
    Result.AddPair('content', FText);
    Result.AddPair('is_audio', FIsAudio);
    if Length(FAttachmentNames) > 0 then
    begin
      var Names := TJSONArray.Create;
      Result.AddPair('attachment_names', Names);
      for var Name in FAttachmentNames do
        Names.Add(Name);
    end;
    if Length(FImages) > 0 then
    begin
      var JImages := TJSONArray.Create;
      for var Img in FImages do
        JImages.Add(Img);
      Result.AddPair('images', JImages);
    end;
    Result.AddPair('func_name', FFuncName);
    Result.AddPair('func_args', FFuncArgs);
    Result.AddPair('func_state', Ord(FFuncState));
  except
    Result.Free;
    raise;
  end;
end;

procedure TFrameMessage.MarkdownLinkClick(const Sender: TObject; const Url: string);
begin
  if Url.StartsWith('https://', True) or Url.StartsWith('http://', True) then
    OpenUrl(Url);
end;

procedure TFrameMessage.MarkdownResolveImage(const Sender: TObject; const Url: string; const Bitmap: TBitmap; var Handled: Boolean);
begin
  // Chat markdown is untrusted. Images from the generation API use the gallery.
  Handled := True;
end;

procedure TFrameMessage.MarkdownMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; var Handled: Boolean);
var
  ParentObject: TFmxObject;
begin
  if (Root = nil) or (Root.Captured <> IControl(FMarkdownViewer)) then
    Exit;

  ParentObject := Parent;
  while (ParentObject <> nil) and not (ParentObject is TCustomScrollBox) do
    ParentObject := ParentObject.Parent;
  if ParentObject is TCustomScrollBox then
  begin
    var ScrollBox := TCustomScrollBox(ParentObject);
    if ssTouch in Shift then
      ScrollBox.ViewportPosition := ScrollBox.ViewportPosition + PointF(0, WheelDelta)
    else
      ScrollBox.AniCalculations.MouseWheel(0, -WheelDelta);
    Handled := True;
  end;
end;

procedure TFrameMessage.FrameResize(Sender: TObject);
begin
  LayoutContent.Width := EnsureRange(Width - LayoutClient.Padding.Left - LayoutClient.Padding.Right,
    0, MaxMessageWidth);
  UpdateContentSize;
end;

procedure TFrameMessage.UpdateBufferText(const Id, Text: string);
begin
  if Assigned(FOnTextUpdated) then
    FOnTextUpdated(Self, Id, Text);
end;

procedure TFrameMessage.MenuItemEditClick(Sender: TObject);
begin
  if not MenuItemEdit.Enabled then
    Exit;
  Manager.OverlayContainer.BringToFront;
  TFrameTextEditor.Execute(Manager.OverlayContainer,
    procedure(Frame: TFrameTextEditor)
    begin
      Frame.LabelCaption.Text := 'Message edit';
      Frame.MemoText.Text := Text;
    end,
    procedure(Frame: TFrameTextEditor; Success: Boolean)
    begin
      if Success then
      begin
        Text := Frame.MemoText.Text;
        UpdateBufferText(Id, Text);
      end;
    end);
end;

procedure TFrameMessage.SetFuncArgs(const Value: string);
begin
  FFuncArgs := Value;
  LabelGPTFunc.Hint := 'Arsg: '#13#10 + Value;
end;

procedure TFrameMessage.SetFuncName(const Value: string);
begin
  FFuncName := Value;
  LayoutFunc.Visible := not FFuncName.IsEmpty;
  LabelGPTFunc.Text := Value;
end;

procedure TFrameMessage.SetFuncState(const Value: TMessageFuncState);
begin
  FFuncState := Value;
  AniIndicatorFunc.Visible := Value = TMessageFuncState.Executing;
  AniIndicatorFunc.Enabled := AniIndicatorFunc.Visible;
  ButtonExecuteFunc.Enabled := Value in [TMessageFuncState.Error, TMessageFuncState.Wait];
  PathSuccess.Visible := Value = TMessageFuncState.Success;
  PathError.Visible := Value = TMessageFuncState.Error;
  PathWait.Visible := Value = TMessageFuncState.Wait;
end;

procedure TFrameMessage.SetId(const Value: string);
begin
  FId := Value;
end;

procedure TFrameMessage.SetImages(const Value: TArray<string>);
begin
  FImages := Value;
  FlowLayoutImages.BeginUpdate;
  try
    while FlowLayoutImages.ControlsCount > 0 do
    begin
      var ImageFrame := TFrameImage(FlowLayoutImages.Controls[0]);
      if (Root <> nil) and (Root.Captured <> nil) and ImageFrame.IsChild(Root.Captured.GetObject) then
        Root.Captured := nil;
      ImageFrame.RectangleImage.OnClick := nil;
      ImageFrame.RectangleImage.OnPaint := nil;
      ImageFrame.MenuItemCopy.OnClick := nil;
      ImageFrame.Release;
    end;
    for var Item in FImages do
    begin
      var Frame := TFrameImage.Create(FlowLayoutImages);
      Frame.Parent := FlowLayoutImages;
      Frame.AllowDownload := FAllowImageDownloads;
      Frame.Image := Item;
    end;
  finally
    FlowLayoutImages.EndUpdate;
  end;
  FlowLayoutImages.Visible := FlowLayoutImages.ControlsCount > 0;
  UpdateContentSize;
end;

procedure TFrameMessage.SetIsAudio(const Value: Boolean);
begin
  FIsAudio := Value;
  LayoutAudio.Visible := FIsAudio;
  RectangleAudioCompact.Visible := FIsAudio;
end;

procedure TFrameMessage.SetIsError(const Value: Boolean);
begin
  FIsError := Value;
  UpdateMarkdownColor;
end;

procedure TFrameMessage.SetMessageRole(const Value: TMessageKind);
begin
  FMessageRole := Value;
  UpdateMessageRole;
end;

procedure TFrameMessage.SetMode(const Value: TWindowMode);
begin
  FMode := Value;
  UpdateMode;
  UpdateContentSize;
end;

procedure TFrameMessage.SetOnDelete(const Value: TNotifyEvent);
begin
  FOnDelete := Value;
end;

procedure TFrameMessage.SetOnFuncExecute(const Value: TOnFuncExecute);
begin
  FOnFuncExecute := Value;
end;

procedure TFrameMessage.SetOnTextUpdated(const Value: TOnTextUpdated);
begin
  FOnTextUpdated := Value;
end;

procedure TFrameMessage.UpdateMarkdownColor;
var
  TextColor: TAlphaColor;
begin
  if FMarkdownViewer = nil then
    Exit;
  if FIsError or (FMessageRole = TMessageKind.Error) then
    TextColor := ColorError
  else if FMessageRole = TMessageKind.Assistant then
    TextColor := ColorBot
  else
    TextColor := ColorUser;

  if FMarkdownViewer.Theme.TextColor <> TextColor then
  begin
    FMarkdownViewer.Theme.TextColor := TextColor;
    FMarkdownViewer.Relayout;
  end;
end;

procedure TFrameMessage.UpdateMessageRole;
begin
  RectangleUser.Visible := FMessageRole = TMessageKind.User;
  RectangleBot.Visible := FMessageRole = TMessageKind.Assistant;
  RectangleSystem.Visible := FMessageRole = TMessageKind.System;
  RectangleError.Visible := FMessageRole = TMessageKind.Error;
  RectangleFunc.Visible := FMessageRole = TMessageKind.Func;

  if FMessageRole = TMessageKind.Assistant then
    RectangleBG.Fill.Color := BGColorBot
  else
    RectangleBG.Fill.Color := BGColorUser;
  UpdateMarkdownColor;
end;

procedure TFrameMessage.UpdateSvgPreviews;
const
  SvgPattern = '<svg(?=\s|>).*?</svg\s*>';
var
  Preview: TFrameSVG;
begin
  LayoutSvgPreviews.BeginUpdate;
  try
    while LayoutSvgPreviews.ControlsCount > 0 do
    begin
      Preview := TFrameSVG(LayoutSvgPreviews.Controls[0]);
      if (Root <> nil) and (Root.Captured <> nil) and
        Preview.IsChild(Root.Captured.GetObject) then
        Root.Captured := nil;
      Preview.Release;
    end;

    var Height := 0.0;
    for var Match in TRegEx.Matches(FText, SvgPattern, [roIgnoreCase, roSingleLine]) do
    begin
      Preview := TFrameSVG.Create(LayoutSvgPreviews, Match.Value);
      Preview.HitTest := False;
      Preview.Position.Y := Height;
      Preview.Parent := LayoutSvgPreviews;
      Preview.Align := TAlignLayout.Top;
      Height := Height + Preview.Height;
    end;
    LayoutSvgPreviews.Height := Height;
    LayoutSvgPreviews.Visible := Height > 0;
  finally
    LayoutSvgPreviews.EndUpdate;
  end;
end;

function MessageMarkdown(const Value: string): string;
begin
  Result := Value;
  var Candidate := Value.Trim;
  if not (Candidate.StartsWith('{') or Candidate.StartsWith('[')) then
    Exit;

  var Json := TJSONObject.ParseJSONValue(Candidate);
  try
    if (Json is TJSONObject) or (Json is TJSONArray) then
      Result := '~~~json' + sLineBreak + Candidate + sLineBreak + '~~~';
  finally
    Json.Free;
  end;
end;

procedure TFrameMessage.SetText(const Value: string);
begin
  if FText = Value then
    Exit;
  FText := Value;
  RenderText;
end;

procedure TFrameMessage.AppendStreamText(const Delta: string);
begin
  MenuItemDelete.Enabled := False;
  ButtonDeleteCompact.Enabled := False;
  LayoutMarkdown.Visible := True;
  FText := FText + Delta;
  // The chat timer has already batched the input. Lay out the message
  // before painting so a hidden or zero-height viewport can grow.
  FMarkdownViewer.Text := FText;
  UpdateContentSize;
end;

procedure TFrameMessage.FinishStreamText(const Value: string);
begin
  FText := Value;
  RenderText;
  MenuItemDelete.Enabled := True;
  ButtonDeleteCompact.Enabled := True;
end;

procedure TFrameMessage.SetAttachmentNames(const Value: TArray<string>);
begin
  if (Length(FAttachmentNames) = 0) and (Length(Value) = 0) then
    Exit;
  FAttachmentNames := Value;
  RenderText;
end;

procedure TFrameMessage.RenderText;
begin
  MenuItemEdit.Enabled := not FText.Trim.IsEmpty;
  ButtonEditCompact.Enabled := MenuItemEdit.Enabled;
  var Markdown := MessageMarkdown(FText);
  for var Name in FAttachmentNames do
  begin
    var SingleLineName := Name.Replace(#13, ' ').Replace(#10, ' ');
    var Fence: string := '`';
    while SingleLineName.Contains(Fence) do
      Fence := Fence + '`';
    if not Markdown.IsEmpty then
      Markdown := Markdown + sLineBreak + sLineBreak;
    Markdown := Markdown + 'File: ' + Fence + ' ' + SingleLineName + ' ' + Fence;
  end;
  LayoutMarkdown.Visible := MenuItemEdit.Enabled or (Length(FAttachmentNames) > 0);
  FMarkdownViewer.Text := Markdown;
  UpdateSvgPreviews;
  UpdateMode;
  UpdateContentSize;
end;

end.


unit ChatGPT.ChatSettings;

interface

uses
  System.SysUtils, System.Types, System.UITypes, System.Classes, System.Variants,
  FMX.Types, FMX.Graphics, FMX.Controls, FMX.Forms, FMX.Dialogs, FMX.StdCtrls,
  ChatGPT.Overlay, FMX.Objects, FMX.Edit, FMX.Controls.Presentation, FMX.Layouts,
  ChatGPT.Classes, FMX.ComboEdit, OpenAI, OpenAI.API;

type
  TFrameChatSettings = class(TFrameOveraly)
    LayoutClient: TLayout;
    RectangleFrame: TRectangle;
    LayoutActs: TLayout;
    ButtonCancel: TButton;
    ButtonOk: TButton;
    VertScrollBox: TVertScrollBox;
    LayoutModel: TLayout;
    ComboEditModel: TComboEdit;
    ButtonRefreshModels: TButton;
    PathRefreshModels: TPath;
    EditMaxTokens: TEdit;
    ClearEditButton3: TClearEditButton;
    Path2: TPath;
    EditQueryMaxToken: TEdit;
    ClearEditButton4: TClearEditButton;
    Path3: TPath;
    Label1: TLabel;
    Label16: TLabel;
    Label17: TLabel;
    Label18: TLabel;
    Label19: TLabel;
    Label3: TLabel;
    Label4: TLabel;
    Label8: TLabel;
    Label9: TLabel;
    Layout3: TLayout;
    TrackBarTemp: TTrackBar;
    LabelTemp: TLabel;
    Layout1: TLayout;
    TrackBarPP: TTrackBar;
    LabelPP: TLabel;
    Label12: TLabel;
    Label11: TLabel;
    Label15: TLabel;
    Layout5: TLayout;
    TrackBarFP: TTrackBar;
    LabelFP: TLabel;
    Label13: TLabel;
    Label28: TLabel;
    Layout6: TLayout;
    TrackBarTopP: TTrackBar;
    LabelTopP: TLabel;
    Label30: TLabel;
    LabelAppearance: TLabel;
    Layout7: TLayout;
    SwitchUseFunctions: TSwitch;
    Label34: TLabel;
    Label35: TLabel;
    Layout9: TLayout;
    SwitchAutoExecFuncs: TSwitch;
    Label37: TLabel;
    Layout2: TLayout;
    procedure TrackBarTempTracking(Sender: TObject);
    procedure ButtonCancelClick(Sender: TObject);
    procedure ButtonOkClick(Sender: TObject);
    procedure FrameResize(Sender: TObject);
    procedure RectangleBGClick(Sender: TObject);
    procedure TrackBarPPTracking(Sender: TObject);
    procedure TrackBarFPTracking(Sender: TObject);
    procedure TrackBarTopPTracking(Sender: TObject);
    procedure ButtonRefreshModelsClick(Sender: TObject);
    procedure ComboEditModelMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; var Handled: Boolean);
  private
    FProcCallback: TProc<TFrameChatSettings, Boolean>;
    FLayoutClientWidth, FLayoutClientHeight: Single;
    FModelConnection: IOpenAI;
    FModelRequest: IRequestCancellation;
    procedure StopModelLookup;
  protected
    procedure SetMode(const Value: TWindowMode); override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor Destroy; override;
    procedure Release; override;
    procedure ConfigureModelLookup(const Connection: IOpenAI);
    procedure Cancel; override;
    class procedure Execute(AParent: TControl; ProcSet: TProc<TFrameChatSettings>; ProcExecuted: TProc<TFrameChatSettings, Boolean>);
  end;

var
  FrameChatSettings: TFrameChatSettings;

implementation

uses
  System.Math, FMX.Ani, HGM.FMX.Ani, ChatGPT.Manager;

{$R *.fmx}

{ TFrameChatSettings }

procedure TFrameChatSettings.Cancel;
begin
  if Assigned(FProcCallback) then
    FProcCallback(Self, False);
  Release;
end;

procedure TFrameChatSettings.ComboEditModelMouseWheel(Sender: TObject; Shift: TShiftState; WheelDelta: Integer; var Handled: Boolean);
begin
  Handled := True;
  VertScrollBox.AniCalculations.MouseWheel(0, -WheelDelta);
end;

procedure TFrameChatSettings.ButtonCancelClick(Sender: TObject);
begin
  Cancel;
end;

procedure TFrameChatSettings.ButtonOkClick(Sender: TObject);
begin
  if Assigned(FProcCallback) then
    FProcCallback(Self, True);
  Release;
end;

constructor TFrameChatSettings.Create(AOwner: TComponent);
begin
  inherited;
  FLayoutClientWidth := LayoutClient.Width;
  FLayoutClientHeight := LayoutClient.Height;
  VertScrollBox.AniCalculations.Animation := True;
  //VertScrollBox.AniCalculations.Interval := 1;
  VertScrollBox.AniCalculations.Averaging := True;
  VertScrollBox.ViewportPosition := TPoint.Zero;
  ApplyChatModels(ComboEditModel, PublicChatModels);
  Label8.Text := 'Model (public catalog)';
  Name := '';
end;

procedure TFrameChatSettings.ConfigureModelLookup(const Connection: IOpenAI);
begin
  StopModelLookup;
  var HasToken := (Connection <> nil) and not Connection.Token.Trim.IsEmpty;
  if HasToken then
    FModelConnection := SnapshotOpenAI(Connection);
  ComboEditModel.Enabled := True;
  ButtonRefreshModels.Enabled := HasToken;
  ShowCachedChatModels(ComboEditModel, Label8, FModelConnection);
end;

procedure TFrameChatSettings.ButtonRefreshModelsClick(Sender: TObject);
begin
  if ButtonRefreshModels.Enabled then
    FModelRequest := RefreshChatModels(ComboEditModel, Label8, ButtonRefreshModels, SnapshotOpenAI(FModelConnection));
end;

procedure TFrameChatSettings.StopModelLookup;
begin
  if FModelRequest <> nil then
    FModelRequest.Cancel;
  FModelRequest := nil;
  FModelConnection := nil;
end;

destructor TFrameChatSettings.Destroy;
begin
  StopModelLookup;
  inherited;
end;

procedure TFrameChatSettings.Release;
begin
  StopModelLookup;
  inherited;
end;

class procedure TFrameChatSettings.Execute(AParent: TControl; ProcSet: TProc<TFrameChatSettings>; ProcExecuted: TProc<TFrameChatSettings, Boolean>);
begin
  var Frame := TFrameChatSettings.Create(AParent);
  Frame.Parent := AParent;
  Frame.FProcCallback := ProcExecuted;
  Frame.Align := TAlignLayout.Contents;
  Frame.BringToFront;
  if Assigned(ProcSet) then
    ProcSet(Frame);
  Frame.TrackBarTempTracking(nil);
  Frame.TrackBarPPTracking(nil);
  Frame.TrackBarFPTracking(nil);
  Frame.TrackBarTopPTracking(nil);
  Frame.ButtonCancel.SetFocus;
end;

procedure TFrameChatSettings.FrameResize(Sender: TObject);
begin
  LayoutClient.Width := Min(FLayoutClientWidth, Width);
  LayoutClient.Height := Min(FLayoutClientHeight, Height);
end;

procedure TFrameChatSettings.RectangleBGClick(Sender: TObject);
begin
  Cancel;
end;

procedure TFrameChatSettings.SetMode(const Value: TWindowMode);
begin
  inherited;
  if Mode = TWindowMode.Compact then
  begin
    LayoutClient.Align := TAlignLayout.Client;
    RectangleFrame.Corners := [];
  end
  else
  begin
    LayoutClient.Align := TAlignLayout.Center;
    RectangleFrame.Corners := AllCorners;
  end;
  FrameResize(nil);
end;

procedure TFrameChatSettings.TrackBarFPTracking(Sender: TObject);
begin
  LabelFP.Text := FormatFloat('0.0', TrackBarFP.Value / 10);
end;

procedure TFrameChatSettings.TrackBarPPTracking(Sender: TObject);
begin
  LabelPP.Text := FormatFloat('0.0', TrackBarPP.Value / 10);
end;

procedure TFrameChatSettings.TrackBarTempTracking(Sender: TObject);
begin
  LabelTemp.Text := FormatFloat('0.0', TrackBarTemp.Value / 10);
end;

procedure TFrameChatSettings.TrackBarTopPTracking(Sender: TObject);
begin
  LabelTopP.Text := FormatFloat('0.0', TrackBarTopP.Value / 10);
end;

end.


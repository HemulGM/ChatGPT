unit ChatGPT.Manager;

interface

uses
  System.SysUtils, System.Classes, System.Actions, FMX.Controls, FMX.ActnList,
  FMX.StdActns, FMX.Graphics, FMX.MediaLibrary.Actions, System.ImageList,
  System.Generics.Collections, FMX.ImgList, FMX.SVGIconImageList,
  OpenAI.Chat.Functions, OpenAI, OpenAI.API, FMX.ComboEdit, FMX.StdCtrls;

type
  TModelData = record
    Name: string;
    Context: Integer;
    Tokens: Integer;
    DataDate: string;
    class function Create(const Name: string; Context, Tokens: Integer; const DataDate: string): TModelData; static;
  end;

  TManager = class(TDataModule)
    SVGIconImageList: TSVGIconImageList;
    ActionListMain: TActionList;
    ShowShareSheetAction: TShowShareSheetAction;
    procedure ShowShareSheetActionBeforeExecute(Sender: TObject);
  private
    FShareBitmap: TBitmap;
    FCanShare: Boolean;
    FAppFolder: string;
    FImagesCacheFolder: string;
    FAudioCacheFolder: string;
    FSendByEnter: Boolean;
    FOverlayContainer: TControl;
    FGPTFuncList: TList<IChatFunction>;
    function GetCanShare: Boolean;
    procedure CreateAppFolder;
    procedure SetSendByEnter(const Value: Boolean);
    procedure SetOverlayContainer(const Value: TControl);
    procedure SetGPTFuncList(const Value: TList<IChatFunction>);
  public
    procedure ShareBitmap(Bitmap: TBitmap);
    property CanShare: Boolean read FCanShare;
    property AudioCacheFolder: string read FAudioCacheFolder;
    property ImagesCacheFolder: string read FImagesCacheFolder;
    property AppFolder: string read FAppFolder;
    property SendByEnter: Boolean read FSendByEnter write SetSendByEnter;
    property OverlayContainer: TControl read FOverlayContainer write SetOverlayContainer;
    property GPTFuncList: TList<IChatFunction> read FGPTFuncList write SetGPTFuncList;
    constructor Create(AOwner: TComponent); override;
  end;

function PublicChatModels: TArray<TModelData>;

procedure ApplyChatModels(Combo: TComboEdit; const Models: TArray<TModelData>; ShowDetails: Boolean = False);

function SnapshotOpenAI(const Source: IOpenAI): IOpenAI;

function ShowCachedChatModels(Combo: TComboEdit; StatusLabel: TLabel; const Client: IOpenAI; ShowDetails: Boolean = False): Boolean;

function RefreshChatModels(Combo: TComboEdit; StatusLabel: TLabel; RefreshButton: TButton; const Client: IOpenAI; ShowDetails: Boolean = False): IRequestCancellation;

var
  Manager: TManager;

implementation

{%CLASSGROUP 'FMX.Controls.TControl'}

uses
  FMX.platform, FMX.Dialogs, FMX.MediaLibrary, FMX.ComboEdit.Style,
  {$IFDEF MSWINDOWS}Winapi.Windows, {$ENDIF}
  System.IOUtils, System.Threading, System.Net.URLClient, System.JSON,
  System.Hash, OpenAI.Models, HGM.FMX.Image;

{$R *.dfm}

type
  TModelListUpdate = class(TComponent)
  private
    FCombo: TComboEdit;
    FPreviousClosePopup: TNotifyEvent;
    FPendingUpdate: TProc;
    FUpdateQueued: Boolean;
    procedure PopupClosed(Sender: TObject);
    procedure RunPendingUpdate;
  public
    constructor Create(ACombo: TComboEdit); reintroduce;
    destructor Destroy; override;
    procedure Submit(const Update: TProc);
  end;

constructor TModelListUpdate.Create(ACombo: TComboEdit);
begin
  inherited Create(ACombo);
  Name := 'ModelListUpdate';
  FCombo := ACombo;
  FPreviousClosePopup := FCombo.OnClosePopup;
  FCombo.OnClosePopup := PopupClosed;
end;

destructor TModelListUpdate.Destroy;
begin
  TThread.RemoveQueuedEvents(RunPendingUpdate);
  inherited;
end;

procedure TModelListUpdate.PopupClosed(Sender: TObject);
begin
  if Assigned(FPendingUpdate) and not FUpdateQueued then
  begin
    FUpdateQueued := True;
    // Let FMX finish closing the popup before changing its items.
    TThread.ForceQueue(nil, RunPendingUpdate);
  end;
  if Assigned(FPreviousClosePopup) then
    FPreviousClosePopup(Sender);
end;

procedure TModelListUpdate.RunPendingUpdate;
begin
  FUpdateQueued := False;
  if (csDestroying in FCombo.ComponentState) or FCombo.DroppedDown then
    Exit;
  var Update := FPendingUpdate;
  FPendingUpdate := nil;
  if Assigned(Update) then
    Update();
end;

procedure TModelListUpdate.Submit(const Update: TProc);
begin
  FPendingUpdate := Update;
  if not FUpdateQueued then
    RunPendingUpdate;
end;

procedure UpdateModelList(Combo: TComboEdit; const Update: TProc);
begin
  var Pending := Combo.FindComponent('ModelListUpdate') as TModelListUpdate;
  if Pending = nil then
  begin
    if not Combo.DroppedDown then
    begin
      Update();
      Exit;
    end;
    Pending := TModelListUpdate.Create(Combo);
  end;
  Pending.Submit(Update);
end;

constructor TManager.Create(AOwner: TComponent);
begin
  inherited;
  FCanShare := GetCanShare;

  {$IFDEF IOS}
  FAppFolder := TPath.Combine(TPath.GetDocumentsPath, 'ChatGPT');
  {$ELSE}
  FAppFolder := TPath.Combine(TPath.GetHomePath, 'ChatGPT');
  {$ENDIF}

  FImagesCacheFolder := TPath.Combine(FAppFolder, 'images');
  FAudioCacheFolder := TPath.Combine(FAppFolder, 'audios');
  FMX.Graphics.TBitmap.CachePath := FImagesCacheFolder;
  CreateAppFolder;
end;

function PublicChatModels: TArray<TModelData>;
begin
  // Public model catalog, November 2026. Entries support Chat Completions.
  Result := [
      TModelData.Create('gpt-6.2-astra', 1050000, 128000, 'May 2026'),
      TModelData.Create('gpt-6.2-sol', 1050000, 128000, 'Jun 2026'),
      TModelData.Create('gpt-6.1-terra', 1050000, 128000, 'Jun 2026'),
      TModelData.Create('gpt-6-luna', 1050000, 128000, 'May 2026'),
      TModelData.Create('gpt-5.5', 1050000, 128000, 'Dec 2025'),
      TModelData.Create('gpt-5.4', 1050000, 128000, 'Aug 2025'),
      TModelData.Create('gpt-5.4-mini', 400000, 128000, 'Aug 2025')];
end;

procedure ApplyChatModelsNow(Combo: TComboEdit; const Models: TArray<TModelData>; ShowDetails: Boolean);
begin
  var Selected := Combo.Text;
  Combo.Items.BeginUpdate;
  try
    Combo.Items.Clear;
    for var Entry in Models do
      Combo.Items.Add(Entry.Name);
  finally
    Combo.Items.EndUpdate;
  end;
  Combo.ItemIndex := Combo.Items.IndexOf(Selected);
  Combo.Text := Selected;
  if not ShowDetails or not (Combo.Presentation is TStyledComboEdit) then
    Exit;

  var List := TStyledComboEdit(Combo.Presentation).ListBox;
  if List = nil then
    Exit;
  for var Index := 0 to List.Count - 1 do
  begin
    if Index >= Length(Models) then
      Break;
    if Models[Index].Context = 0 then
    begin
      List.ListItems[Index].StyleLookup := '';
      Continue;
    end;
    var Item := List.ListItems[Index];
    Item.StyleLookup := 'listboxitemstyle_model';
    Item.StylesData['context'] := Models[Index].Context.ToString;
    Item.StylesData['tokens'] := Models[Index].Tokens.ToString;
    Item.StylesData['datadate'] := Models[Index].DataDate;
    Item.StylesData['legacy.Visible'] := False;
  end;
end;

procedure ApplyChatModels(Combo: TComboEdit; const Models: TArray<TModelData>; ShowDetails: Boolean);
begin
  var NewModels := Models;
  UpdateModelList(Combo,
    procedure
    begin
      ApplyChatModelsNow(Combo, NewModels, ShowDetails);
    end);
end;

function SnapshotOpenAI(const Source: IOpenAI): IOpenAI;
begin
  Result := TOpenAI.Create(Source.Token);
  Result.BaseUrl := Source.BaseUrl;
  Result.Organization := Source.Organization;
  Result.API.CustomHeaders := Copy(Source.API.CustomHeaders);
  Result.API.ProxySettings := Source.API.ProxySettings;
  Result.API.ConnectionTimeout := Source.API.ConnectionTimeout;
  Result.API.ResponseTimeout := Source.API.ResponseTimeout;
  Result.API.SendTimeout := Source.API.SendTimeout;
  Result.API.DisableTokenCheck := Source.API.DisableTokenCheck;
  Result.API.DisableBearerPrefix := Source.API.DisableBearerPrefix;
  Result.API.Project := Source.API.Project;
  Result.API.IsAzure := Source.API.IsAzure;
  Result.API.AzureApiVersion := Source.API.AzureApiVersion;
  Result.API.AzureDeployment := Source.API.AzureDeployment;
end;

function IsOpenAINonChatModel(const Id: string): Boolean;
begin
  // The /models response does not include endpoint capabilities.
  for var Prefix in ['text-embedding-', 'text-moderation-', 'omni-moderation-', 'dall-e-', 'gpt-image-', 'tts-', 'whisper-', 'sora-', 'gpt-live-', 'gpt-realtime-', 'gpt-transcribe', 'gpt-live-transcribe', 'babbage-', 'davinci-'] do
    if Id.StartsWith(Prefix, True) then
      Exit(True);
  Result := Id.Contains('-realtime-') or Id.Contains('-transcribe') or Id.EndsWith('-tts');
end;

function ChatModelCacheFile(const Client: IOpenAI): string;
begin
  var Scope := TJSONArray.Create;
  try
    Scope.Add(Client.BaseUrl.TrimRight(['/']));
    Scope.Add(Client.Token);
    Scope.Add(Client.Organization);
    Scope.Add(Client.API.Project);
    Scope.Add(Client.API.IsAzure);
    Scope.Add(Client.API.AzureApiVersion);
    Scope.Add(Client.API.AzureDeployment);
    Scope.Add(Client.API.DisableBearerPrefix);
    for var Header in Client.API.CustomHeaders do
    begin
      Scope.Add(Header.Name.ToLowerInvariant);
      Scope.Add(Header.Value);
    end;
    var FileName := THashSHA2.GetHashString(Scope.ToJSON) + '.json';
    Result := TPath.Combine(TPath.Combine(Manager.AppFolder, 'models'), FileName);
  finally
    Scope.Free;
  end;
end;

function IsOpenAIEndpoint(const BaseUrl: string): Boolean;
begin
  Result := SameText(TURI.Create(BaseUrl).Host, 'api.openai.com');
end;

function DescribeChatModels(const Names: TArray<string>; IsOpenAI: Boolean): TArray<TModelData>;
begin
  var Catalog := PublicChatModels;
  SetLength(Result, Length(Names));
  for var Index := 0 to High(Names) do
  begin
    Result[Index].Name := Names[Index];
    if IsOpenAI then
      for var Known in Catalog do
        if Known.Name = Names[Index] then
        begin
          Result[Index] := Known;
          Break;
        end;
  end;
end;

function TryReadChatModelCache(const FileName: string; out Names: TArray<string>): Boolean;
begin
  Result := False;
  try
    if not TFile.Exists(FileName) then
      Exit;
    var Data := TJSONObject.ParseJSONValue(TFile.ReadAllText(FileName, TEncoding.UTF8));
    try
      if not (Data is TJSONArray) then
        Exit;
      var List := TJSONArray(Data);
      SetLength(Names, List.Count);
      for var Index := 0 to List.Count - 1 do
      begin
        if not (List.Items[Index] is TJSONString) or List.Items[Index].Value.Trim.IsEmpty then
          Exit;
        Names[Index] := List.Items[Index].Value;
      end;
      Result := True;
    finally
      Data.Free;
    end;
  except
    on E: EInOutError do
      Exit;
    on E: EStreamError do
      Exit;
    on E: EEncodingError do
      Exit;
  end;
end;

procedure WriteChatModelCache(const FileName: string; const Names: TArray<string>; const Cancellation: IRequestCancellation);
begin
  var Data := TJSONArray.Create;
  try
    for var Name in Names do
      Data.Add(Name);
    TDirectory.CreateDirectory(TPath.GetDirectoryName(FileName));
    var TempFile := FileName + '.' + TGUID.NewGuid.ToString + '.tmp';
    try
      TFile.WriteAllText(TempFile, Data.ToJSON, TEncoding.UTF8);
      if Cancellation.IsCancelled then
        Exit;
      {$IFDEF MSWINDOWS}
      if not MoveFileEx(PChar(TempFile), PChar(FileName), MOVEFILE_REPLACE_EXISTING) then
        RaiseLastOSError;
      {$ELSE}
      if not RenameFile(TempFile, FileName) then
        RaiseLastOSError;
      {$ENDIF}
    finally
      if TFile.Exists(TempFile) then
        TFile.Delete(TempFile);
    end;
  finally
    Data.Free;
  end;
end;

function AvailableChatModelNames(const Client: IOpenAI): TArray<string>;
begin
  var Response := Client.Model.List;
  if Response = nil then
    raise EInvalidOperation.Create('No model list was returned');
  try
    var IsOpenAI := IsOpenAIEndpoint(Client.BaseUrl);
    var Names := TStringList.Create;
    try
      Names.CaseSensitive := True;
      Names.Sorted := True;
      Names.Duplicates := dupIgnore;
      for var Entry in Response.Data do
        if (Entry <> nil) and not Entry.Id.Trim.IsEmpty and
          (not IsOpenAI or not IsOpenAINonChatModel(Entry.Id)) then
          Names.Add(Entry.Id);
      Result := Names.ToStringArray;
    finally
      Names.Free;
    end;
  finally
    Response.Free;
  end;
end;

function ShowCachedChatModels(Combo: TComboEdit; StatusLabel: TLabel; const Client: IOpenAI; ShowDetails: Boolean): Boolean;
begin
  Result := False;
  var Models := PublicChatModels;
  var Status := 'Model (public catalog)';
  if (Client <> nil) and not Client.Token.Trim.IsEmpty then
  begin
    var Names: TArray<string>;
    Result := TryReadChatModelCache(ChatModelCacheFile(Client), Names);
    if Result then
    begin
      Models := DescribeChatModels(Names, IsOpenAIEndpoint(Client.BaseUrl));
      if Length(Models) = 0 then
        Status := 'Model (cached list is empty)'
      else
        Status := 'Model (cached API list)';
    end;
  end;
  UpdateModelList(Combo,
    procedure
    begin
      ApplyChatModelsNow(Combo, Models, ShowDetails);
      StatusLabel.Text := Status;
    end);
end;

function RefreshChatModels(Combo: TComboEdit; StatusLabel: TLabel; RefreshButton: TButton; const Client: IOpenAI; ShowDetails: Boolean): IRequestCancellation;
begin
  Result := nil;
  if (Client = nil) or Client.Token.Trim.IsEmpty or not RefreshButton.Enabled or Combo.DroppedDown then
    Exit;

  var Connection := Client;
  var CacheFile := ChatModelCacheFile(Client);
  var Cancellation: IRequestCancellation := TRequestCancellation.Create;
  Combo.Enabled := False;
  RefreshButton.Enabled := False;
  StatusLabel.Text := 'Model (loading available models...)';
  try
    var Fetch: TProc :=
      procedure
      begin
        var Models: TArray<TModelData>;
        var Status := 'Model (refresh failed, previous list kept)';
        var Succeeded := False;
        if Cancellation.IsCancelled then
          Exit;
        try
          Connection.API.Cancellation := Cancellation;
          var Names := AvailableChatModelNames(Connection);
          Models := DescribeChatModels(Names, IsOpenAIEndpoint(Connection.BaseUrl));
          Succeeded := True;
          if Length(Models) = 0 then
            Status := 'Model (the server returned no chat models)'
          else
            Status := 'Model (available to this API key)';
          if not Cancellation.IsCancelled then
          try
            WriteChatModelCache(CacheFile, Names, Cancellation);
          except
            Status := 'Model (refreshed, cache could not be saved)';
          end;
        except
          // Keep the displayed models and the last successful cache.
        end;
        Connection := nil;
        var Apply: TThreadProcedure :=
          procedure
          begin
            if Cancellation.IsCancelled then
              Exit;
            try
              if Succeeded then
                ApplyChatModelsNow(Combo, Models, ShowDetails);
              StatusLabel.Text := Status;
            finally
              Combo.Enabled := True;
              RefreshButton.Enabled := True;
            end;
          end;
        TThread.ForceQueue(nil, Apply);
      end;
    TTask.Run(Fetch);
    Result := Cancellation;
  except
    Combo.Enabled := True;
    RefreshButton.Enabled := True;
    StatusLabel.Text := 'Model (refresh failed, previous list kept)';
  end;
end;

procedure TManager.CreateAppFolder;
begin
  try
    TDirectory.CreateDirectory(FAppFolder);
    TDirectory.CreateDirectory(FImagesCacheFolder);
    TDirectory.CreateDirectory(FAudioCacheFolder);
  except
    on E: Exception do
      ShowMessage('Error: ' + E.Message);
  end;
end;

procedure TManager.SetGPTFuncList(const Value: TList<IChatFunction>);
begin
  FGPTFuncList := Value;
end;

procedure TManager.SetOverlayContainer(const Value: TControl);
begin
  FOverlayContainer := Value;
end;

procedure TManager.SetSendByEnter(const Value: Boolean);
begin
  FSendByEnter := Value;
end;

procedure TManager.ShareBitmap(Bitmap: FMX.Graphics.TBitmap);
begin
  FShareBitmap := Bitmap;
  ShowShareSheetAction.Execute;
end;

procedure TManager.ShowShareSheetActionBeforeExecute(Sender: TObject);
begin
  ShowShareSheetAction.Bitmap.Assign(FShareBitmap);
end;

function TManager.GetCanShare: Boolean;
begin
  var FSharingService: IFMXShareSheetActionsService;
  Result := TPlatformServices.Current.SupportsPlatformService(IFMXShareSheetActionsService, FSharingService);
end;

{ TModelData }

class function TModelData.Create(const Name: string; Context, Tokens: Integer; const DataDate: string): TModelData;
begin
  Result.Name := Name;
  Result.Context := Context;
  Result.Tokens := Tokens;
  Result.DataDate := DataDate;
end;

end.


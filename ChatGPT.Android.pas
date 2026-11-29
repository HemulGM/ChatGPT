unit ChatGPT.Android;

{$IFDEF ANDROID}

interface

uses
  System.SysUtils, System.Types, System.IOUtils,
  System.Messaging, FMX.Dialogs;

type
  TDialog = class
  private
    FProc: TProc<string, string>;
    FMaxBytes: Int64;
    FAudio: Boolean;
    FRequestCode: Integer;
    procedure ResultCallback(const Sender: TObject; const M: TMessage);
  public
    constructor Create;
    destructor Destroy; override;
    procedure Show(const MimeType: string; MaxBytes: Int64; Proc: TProc<string, string>);
  end;

procedure OpenFileDialog(const MimeType: string; Proc: TProc<string>); overload;

procedure OpenFileDialog(const MimeType: string; MaxBytes: Int64; Proc: TProc<string, string>); overload;

implementation

uses
  System.Classes, Androidapi.Helpers, Androidapi.JNIBridge, Androidapi.JNI.Os,
  Androidapi.JNI.GraphicsContentViewText, Androidapi.JNI.JavaTypes,
  Androidapi.JNI.Webkit, Androidapi.JNI.Net, Androidapi.JNI.App,
  Androidapi.JNI.Support, FMX.Platform.Android;

var
  NextRequestCode: Integer = $4200;

constructor TDialog.Create;
begin
  inherited;
  Inc(NextRequestCode);
  if NextRequestCode > $4FFF then
    NextRequestCode := $4201;
  FRequestCode := NextRequestCode;
  TMessageManager.DefaultManager.SubscribeToMessage(TMessageResultNotification, ResultCallback);
end;

destructor TDialog.Destroy;
begin
  TMessageManager.DefaultManager.Unsubscribe(TMessageResultNotification, ResultCallback);
  inherited;
end;

function CopyFileFromUri(Uri: Jnet_Uri; MaxBytes: Int64; Audio: Boolean; out DisplayName: string): string;
const
  ChunkBytes = 32 * 1024;
begin
  if Uri = nil then
    raise EArgumentNilException.Create('No file URI was returned');

  var Resolver := TAndroidHelper.Context.getContentResolver;
  var Extension := '';
  if Audio then
  begin
    Extension := JStringToString(TJMimeTypeMap.JavaClass.getSingleton
      .getExtensionFromMimeType(Resolver.getType(Uri)));
    if Extension.IsEmpty or (Length(Extension) > 10) then
      Extension := 'wav';
    for var C in Extension do
      if not CharInSet(C, ['a'..'z', 'A'..'Z', '0'..'9']) then
        raise EArgumentException.Create('Invalid file type returned by the audio provider');
    Extension := '.' + Extension;
  end
  else
  begin
    var Columns := TJavaObjectArray<JString>.Create(1);
    try
      Columns.Items[0] := StringToJString('_display_name');
      var Cursor := Resolver.query(Uri, Columns, nil, nil, nil);
      if Cursor <> nil then
        try
          if Cursor.moveToFirst and (Cursor.getColumnCount > 0) then
            DisplayName := JStringToString(Cursor.getString(0));
        finally
          Cursor.close;
        end;
    finally
      Columns.Free;
    end;
    if DisplayName.IsEmpty then
      DisplayName := JStringToString(Uri.getLastPathSegment);
  end;

  Result := TPath.Combine(TPath.GetTempPath, TPath.GetRandomFileName + Extension);
  var Input := Resolver.openInputStream(Uri);
  if Input = nil then
    raise EInOutError.Create('Unable to open the selected file');
  try
    try
      var Target := TFileStream.Create(Result, fmCreate);
      try
        var JavaBuffer := TJavaArray<Byte>.Create(ChunkBytes);
        try
          var Buffer: TBytes;
          SetLength(Buffer, ChunkBytes);
          var Count := Input.read(JavaBuffer);
          while Count > 0 do
          begin
            if Target.Size + Count > MaxBytes then
              raise EInOutError.Create('The selected file exceeds the size limit');
            for var Index := 0 to Count - 1 do
              Buffer[Index] := JavaBuffer.Items[Index];
            Target.WriteBuffer(Buffer[0], Count);
            Count := Input.read(JavaBuffer);
          end;
          if Target.Size = 0 then
            raise EInOutError.Create('The selected file is empty');
        finally
          JavaBuffer.Free;
        end;
      finally
        Target.Free;
      end;
    finally
      Input.close;
    end;
  except
    if TFile.Exists(Result) then
      TFile.Delete(Result);
    raise;
  end;
end;

procedure TDialog.ResultCallback(const Sender: TObject; const M: TMessage);
begin
  var Notification := TMessageResultNotification(M);
  if Notification.RequestCode <> FRequestCode then
    Exit;

  try
    if (Notification.ResultCode = TJActivity.JavaClass.RESULT_OK) and (Notification.Value <> nil) then
    try
      var DisplayName: string;
      var FileName := CopyFileFromUri(Notification.Value.getData, FMaxBytes, FAudio, DisplayName);
      FProc(FileName, DisplayName);
    except
      on E: Exception do
        ShowMessage(E.Message);
    end;
  finally
    Free;
  end;
end;

procedure TDialog.Show(const MimeType: string; MaxBytes: Int64; Proc: TProc<string, string>);
begin
  FProc := Proc;
  FMaxBytes := MaxBytes;
  FAudio := MimeType = 'audio/*';
  var Intent: JIntent := TJIntent.Create;
  Intent.setAction(TJIntent.JavaClass.ACTION_OPEN_DOCUMENT);
  Intent.addCategory(TJIntent.JavaClass.CATEGORY_OPENABLE);
  Intent.setType(StringToJString(MimeType));
  //Intent.putExtra(TJIntent.JavaClass.EXTRA_ALLOW_MULTIPLE, False);
  MainActivity.startActivityForResult(Intent, FRequestCode);
end;

procedure OpenFileDialog(const MimeType: string; Proc: TProc<string>);
begin
  OpenFileDialog(MimeType, 25 * 1024 * 1024,
    procedure(FileName, DisplayName: string)
    begin
      Proc(FileName);
    end);
end;

procedure OpenFileDialog(const MimeType: string; MaxBytes: Int64; Proc: TProc<string, string>);
begin
  var Dialog := TDialog.Create;
  try
    Dialog.Show(MimeType, MaxBytes, Proc);
  except
    Dialog.Free;
    raise;
  end;
end;

{$ELSE}

interface

implementation

{$ENDIF}

end.


unit ChatGPT.iOS;

interface

{$IF Defined(IOS) or Defined(IOS64)}

uses
  System.SysUtils, FMX.Forms;

procedure OpenAttachmentPicker(const Form: TCommonCustomForm; const OnFile: TProc<string, string>);

{$ENDIF}

implementation

{$IF Defined(IOS) or Defined(IOS64)}

uses
  System.Classes, FMX.Dialogs, FMX.Platform.iOS, Macapi.Helpers,
  Macapi.ObjectiveC, iOSapi.Foundation, iOSapi.UIKit;

type
  TAttachmentPicker = class(TOCLocal, UIDocumentPickerDelegate)
  private
    FPicker: UIDocumentPickerViewController;
    FOnFile: TProc<string, string>;
    procedure Attach(const URL: NSURL);
    procedure Dispose;
  public
    destructor Destroy; override;
    procedure Show(const Presenter: UIViewController; const OnFile: TProc<string, string>);
    procedure documentPicker(controller: UIDocumentPickerViewController; didPickDocumentsAtURLs: NSArray); overload; cdecl;
    procedure documentPicker(controller: UIDocumentPickerViewController; didPickDocumentAtURL: NSURL); overload; cdecl;
    procedure documentPickerWasCancelled(controller: UIDocumentPickerViewController); cdecl;
  end;

destructor TAttachmentPicker.Destroy;
begin
  if FPicker <> nil then
  begin
    FPicker.setDelegate(nil);
    FPicker.release;
  end;
  inherited;
end;

procedure TAttachmentPicker.Dispose;
begin
  Free;
end;

procedure TAttachmentPicker.Attach(const URL: NSURL);
begin
  if URL = nil then
    Exit;
  var HasAccess := URL.startAccessingSecurityScopedResource;
  try
    try
      FOnFile(NSStrToStr(URL.path), NSStrToStr(URL.lastPathComponent));
    except
      on E: Exception do
        ShowMessage(E.Message);
    end;
  finally
    if HasAccess then
      URL.stopAccessingSecurityScopedResource;
  end;
end;

procedure TAttachmentPicker.documentPicker(controller: UIDocumentPickerViewController; didPickDocumentsAtURLs: NSArray);
begin
  try
    if didPickDocumentsAtURLs <> nil then
      for var Index := 0 to Integer(didPickDocumentsAtURLs.count) - 1 do
        Attach(TNSURL.Wrap(didPickDocumentsAtURLs.objectAtIndex(Index)));
  finally
    controller.setDelegate(nil);
    TThread.ForceQueue(nil, Dispose);
  end;
end;

procedure TAttachmentPicker.documentPicker(controller: UIDocumentPickerViewController; didPickDocumentAtURL: NSURL);
begin
  try
    Attach(didPickDocumentAtURL);
  finally
    controller.setDelegate(nil);
    TThread.ForceQueue(nil, Dispose);
  end;
end;

procedure TAttachmentPicker.documentPickerWasCancelled(controller: UIDocumentPickerViewController);
begin
  controller.setDelegate(nil);
  TThread.ForceQueue(nil, Dispose);
end;

procedure TAttachmentPicker.Show(const Presenter: UIViewController; const OnFile: TProc<string, string>);
begin
  FOnFile := OnFile;
  var DocumentType := StrToNSStr('public.item');
  var Types := TNSArray.Wrap(TNSArray.OCClass.arrayWithObject((DocumentType as ILocalObject).GetObjectID));
  FPicker := TUIDocumentPickerViewController.Wrap(
    TUIDocumentPickerViewController.Alloc.initWithDocumentTypes(Types, UIDocumentPickerModeImport));
  if FPicker = nil then
    raise EInvalidOperation.Create('Unable to open the file picker');
  FPicker.setDelegate(GetObjectID);
  FPicker.setAllowsMultipleSelection(True);
  Presenter.presentViewController(FPicker, True, nil);
end;

procedure OpenAttachmentPicker(const Form: TCommonCustomForm; const OnFile: TProc<string, string>);
begin
  if (Form = nil) or (Form.Handle = nil) then
    Exit;
  var Window := WindowHandleToPlatform(Form.Handle).Wnd;
  if Window = nil then
    Exit;
  var Presenter := Window.rootViewController;
  if Presenter = nil then
    Exit;
  while Presenter.presentedViewController <> nil do
    Presenter := Presenter.presentedViewController;
  var Picker := TAttachmentPicker.Create;
  try
    Picker.Show(Presenter, OnFile);
  except
    Picker.Free;
    raise;
  end;
end;

{$ENDIF}

end.


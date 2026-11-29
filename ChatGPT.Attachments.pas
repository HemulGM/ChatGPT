unit ChatGPT.Attachments;

interface

uses
  System.SysUtils, System.JSON, OpenAI.Chat;

const
  MaxChatAttachmentBytes = 50 * 1000 * 1000;

type
  TChatAttachment = record
    Id: TGUID;
    Name: string;
    function FilePath(const Folder: string): string;
    class function Store(const Folder, SourcePath, DisplayName: string; AvailableBytes: Int64): TChatAttachment; static;
  end;

  TChatAttachments = TArray<TChatAttachment>;

function AttachmentNames(const Attachments: TChatAttachments): TArray<string>;

function AttachmentsToJson(const Attachments: TChatAttachments): TJSONArray;

function AttachmentsFromJson(const Source: TJSONObject; const Key: string): TChatAttachments;

procedure AddChatAttachments(Params: TChatParams; const Messages: TArray<TChatMessageBuild>; const Attachments: TArray<TChatAttachments>; const Folder: string);

implementation

uses
  System.Classes, System.IOUtils, System.NetEncoding;

function AttachmentMimeType(const Name: string): string;
begin
  var Extension: string;
  var Dot := Name.LastIndexOf('.');
  if Dot >= 0 then
    Extension := Name.Substring(Dot).ToLowerInvariant;
  if Extension = '.pdf' then
    Exit('application/pdf');
  if (Extension = '.jpg') or (Extension = '.jpeg') then
    Exit('image/jpeg');
  if (Extension = '.png') or (Extension = '.webp') or (Extension = '.gif') then
    Exit('image/' + Extension.Substring(1));

  for var TextExtension in ['.txt', '.md', '.csv', '.tsv', '.json', '.jsonl', '.xml', '.yaml', '.yml', '.log', '.ini', '.toml', '.html', '.css', '.sql', '.pas', '.pp', '.dpr', '.dpk', '.dproj', '.fmx', '.dfm', '.js', '.ts', '.py', '.c', '.cpp', '.h', '.hpp', '.cs', '.java', '.go', '.rs', '.sh', '.ps1'] do
    if Extension = TextExtension then
      Exit('text/plain');
  raise EArgumentException.CreateFmt('Unsupported attachment: %s. Select a PDF, an image or a text file.', [Name]);
end;

function TChatAttachment.FilePath(const Folder: string): string;
begin
  Result := TPath.Combine(Folder, Id.ToString);
end;

function DecodeAttachmentText(const Data: TBytes; const Name: string): string; forward;

class function TChatAttachment.Store(const Folder, SourcePath, DisplayName: string; AvailableBytes: Int64): TChatAttachment;
begin
  var CleanName := DisplayName.Replace('\', '/');
  Result.Name := CleanName.Substring(CleanName.LastIndexOf('/') + 1).Replace(#13, ' ').Replace(#10, ' ');
  var MimeType := AttachmentMimeType(Result.Name);
  Result.Id := TGUID.NewGuid;

  var Source := TFileStream.Create(SourcePath, fmOpenRead or fmShareDenyWrite);
  try
    if Source.Size = 0 then
      raise EInOutError.CreateFmt('The selected file is empty: %s', [Result.Name]);
    if Source.Size > AvailableBytes then
      raise EInOutError.Create('The attachments in the draft exceed the 50 MB limit.');
    if MimeType = 'text/plain' then
    begin
      var Data: TBytes;
      SetLength(Data, Source.Size);
      Source.ReadBuffer(Data, Length(Data));
      DecodeAttachmentText(Data, Result.Name);
      Source.Position := 0;
    end;
    TDirectory.CreateDirectory(Folder);
    var Destination := Result.FilePath(Folder);
    try
      var Target := TFileStream.Create(Destination, fmCreate or fmShareExclusive);
      try
        Target.CopyFrom(Source, Source.Size);
      finally
        Target.Free;
      end;
    except
      if TFile.Exists(Destination) then
        TFile.Delete(Destination);
      raise;
    end;
  finally
    Source.Free;
  end;
end;

function AttachmentNames(const Attachments: TChatAttachments): TArray<string>;
begin
  SetLength(Result, Length(Attachments));
  for var Index := 0 to High(Attachments) do
    Result[Index] := Attachments[Index].Name;
end;

function AttachmentsToJson(const Attachments: TChatAttachments): TJSONArray;
begin
  Result := TJSONArray.Create;
  try
    for var Entry in Attachments do
      Result.AddElement(TJSONObject.Create.AddPair('id', Entry.Id.ToString).AddPair('name', Entry.Name));
  except
    Result.Free;
    raise;
  end;
end;

function AttachmentsFromJson(const Source: TJSONObject; const Key: string): TChatAttachments;
begin
  Result := nil;
  var Entries: TJSONArray;
  if not Source.TryGetValue<TJSONArray>(Key, Entries) then
    Exit;

  for var Value in Entries do
    if Value is TJSONObject then
    begin
      var Entry: TChatAttachment;
      Entry.Name := Value.GetValue('name', '');
      try
        Entry.Id := StringToGUID(Value.GetValue('id', ''));
        AttachmentMimeType(Entry.Name);
      except
        on E: EConvertError do
          Continue;
        on E: EArgumentException do
          Continue;
      end;
      if not Entry.Name.Contains('\') and not Entry.Name.Contains('/') then
        Result := Result + [Entry];
    end;
end;

function DecodeAttachmentText(const Data: TBytes; const Name: string): string;
begin
  var Encoding: TEncoding := nil;
  var Offset := TEncoding.GetBufferEncoding(Data, Encoding, TEncoding.UTF8);
  if (Encoding = TEncoding.UTF8) and (Offset < Length(Data)) and
    not Encoding.IsBufferValid(@Data[Offset], Length(Data) - Offset) then
    raise EEncodingError.CreateFmt('Save %s as UTF-8 or UTF-16 before attaching it.', [Name]);
  Result := Encoding.GetString(Data, Offset, Length(Data) - Offset);
  if Result.Contains(#0) then
    raise EEncodingError.CreateFmt('The selected file is not plain text: %s', [Name]);
end;

procedure AddChatAttachments(Params: TChatParams; const Messages: TArray<TChatMessageBuild>; const Attachments: TArray<TChatAttachments>; const Folder: string);
begin
  Params.Messages(Messages);
  var RemainingBytes: Int64 := MaxChatAttachmentBytes;
  var RequestMessages := Params.JSON.GetValue('messages') as TJSONArray;
  for var Index := 0 to High(Attachments) do
    if Length(Attachments[Index]) > 0 then
    begin
      var Parts := TJSONArray.Create;
      try
        if not Messages[Index].Content.IsEmpty then
          Parts.AddElement(TJSONObject.Create.AddPair('type', 'text').AddPair('text', Messages[Index].Content));
        for var Entry in Attachments[Index] do
        begin
          var Path := Entry.FilePath(Folder);
          if not TFile.Exists(Path) then
            raise EInOutError.CreateFmt('Attachment is missing: %s. Remove its message or attach the file again.', [Entry.Name]);
          var Source := TFileStream.Create(Path, fmOpenRead or fmShareDenyWrite);
          var Data: TBytes;
          try
            if Source.Size > RemainingBytes then
              raise EInOutError.Create('Chat attachments exceed 50 MB. Remove some earlier attachment messages.');
            Dec(RemainingBytes, Source.Size);
            SetLength(Data, Source.Size);
            Source.ReadBuffer(Data, Length(Data));
          finally
            Source.Free;
          end;
          var MimeType := AttachmentMimeType(Entry.Name);
          if MimeType = 'text/plain' then
            Parts.AddElement(TJSONObject.Create.AddPair('type', 'text')
              .AddPair('text', 'File: ' + Entry.Name + sLineBreak + DecodeAttachmentText(Data, Entry.Name)))
          else
          begin
            var Encoded := 'data:' + MimeType + ';base64,' + TNetEncoding.Base64String.EncodeBytesToString(Data);
            if MimeType = 'application/pdf' then
              Parts.AddElement(TJSONObject.Create.AddPair('type', 'file').AddPair('file',
                  TJSONObject.Create.AddPair('filename', Entry.Name).AddPair('file_data', Encoded)))
            else
              Parts.AddElement(TJSONObject.Create.AddPair('type', 'image_url').AddPair('image_url',
                  TJSONObject.Create.AddPair('url', Encoded)));
          end;
        end;

        var Message := RequestMessages.Items[Index] as TJSONObject;
        Message.RemovePair('content').Free;
        Message.AddPair('content', Parts);
        Parts := nil;
      finally
        Parts.Free;
      end;
    end;
end;

end.


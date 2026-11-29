unit ChatGPT.MarkdownSyntax;

{$SCOPEDENUMS ON}

interface

implementation

uses
  System.SysUtils, System.StrUtils, Markdown4D.Highlighter.Interfaces,
  Markdown4D.Highlighter.LineScanner, Markdown4D.Highlighter.Pascal,
  Markdown4D.Highlighter.Xml;

type
  TLanguage = (Python, JavaScript, TypeScript, Css);

  TMultilineToken = (None, BlockComment, TemplateString, TripleSingleQuote, TripleDoubleQuote);

  TChatSyntaxScanner = class(TSyntaxLineScanner)
  private
    FLanguage: TLanguage;
    procedure ScanDelimited(const Delimiter: string; Kind: TSyntaxTokenKind; OpeningLength: Integer; Continuation: TMultilineToken = TMultilineToken.None);
    procedure ScanCssIdentifier(Directive: Boolean);
  protected
    procedure Resume; override;
    procedure ScanNext; override;
    function IsKeyword(const Identifier: string): Boolean; override;
  end;

  TChatSyntaxHighlighter = class(TInterfacedObject, IMarkdownSyntaxHighlighter)
  private
    FLanguage: TLanguage;
  public
    constructor Create(Language: TLanguage);
    function InitialState: Integer;
    function TokenizeLine(const Line: string; const State: Integer): TSyntaxLine;
  end;

procedure TChatSyntaxScanner.ScanDelimited(const Delimiter: string; Kind: TSyntaxTokenKind; OpeningLength: Integer; Continuation: TMultilineToken);
begin
  var Start := FPosition;
  Inc(FPosition, OpeningLength);
  while FPosition <= Length(FLine) do
  begin
    if Copy(FLine, FPosition, Length(Delimiter)) = Delimiter then
    begin
      Inc(FPosition, Length(Delimiter));
      Continuation := TMultilineToken.None;
      Break;
    end;

    if (Kind = TSyntaxTokenKind.StringLiteral) and (FLine[FPosition] = #92) and
      (FPosition < Length(FLine)) then
      Inc(FPosition, 2)
    else
      Inc(FPosition);
  end;
  FState := Ord(Continuation);
  FBuilder.Add(Kind, Start, FPosition - Start);
end;

procedure TChatSyntaxScanner.Resume;
begin
  case TMultilineToken(FState) of
    TMultilineToken.BlockComment:
      ScanDelimited('*/', TSyntaxTokenKind.Comment, 0, TMultilineToken.BlockComment);
    TMultilineToken.TemplateString:
      ScanDelimited(#96, TSyntaxTokenKind.StringLiteral, 0, TMultilineToken.TemplateString);
    TMultilineToken.TripleSingleQuote:
      ScanDelimited(#39#39#39, TSyntaxTokenKind.StringLiteral, 0, TMultilineToken.TripleSingleQuote);
    TMultilineToken.TripleDoubleQuote:
      ScanDelimited(#34#34#34, TSyntaxTokenKind.StringLiteral, 0, TMultilineToken.TripleDoubleQuote);
  end;
end;

procedure TChatSyntaxScanner.ScanCssIdentifier(Directive: Boolean);
begin
  var Start := FPosition;
  Inc(FPosition);
  while CharInSet(CharAt(FPosition), IdentifierCharacters + ['-']) do
    Inc(FPosition);

  var Kind := TSyntaxTokenKind.PlainText;
  if Directive then
    Kind := TSyntaxTokenKind.Directive
  else
  begin
    var Next := FPosition;
    while CharInSet(CharAt(Next), [#9, ' ']) do
      Inc(Next);
    if CharAt(Next) = ':' then
      Kind := TSyntaxTokenKind.AttributeName;
  end;
  FBuilder.Add(Kind, Start, FPosition - Start);
end;

procedure TChatSyntaxScanner.ScanNext;
begin
  var Current := FLine[FPosition];
  var Next := CharAt(FPosition + 1);

  if (FLanguage <> TLanguage.Python) and (Current = '/') and (Next = '*') then
    ScanDelimited('*/', TSyntaxTokenKind.Comment, 2, TMultilineToken.BlockComment)
  else if ((FLanguage = TLanguage.Python) and (Current = '#')) or
    ((FLanguage in [TLanguage.JavaScript, TLanguage.TypeScript]) and (Current = '/') and (Next = '/')) then
    TakeRestOfLine(TSyntaxTokenKind.Comment)
  else if (FLanguage = TLanguage.Python) and (Current = Next) and (Current = CharAt(FPosition + 2)) and
    CharInSet(Current, [#39, #34]) then
  begin
    if Current = #39 then
      ScanDelimited(#39#39#39, TSyntaxTokenKind.StringLiteral, 3, TMultilineToken.TripleSingleQuote)
    else
      ScanDelimited(#34#34#34, TSyntaxTokenKind.StringLiteral, 3, TMultilineToken.TripleDoubleQuote);
  end
  else if (FLanguage in [TLanguage.JavaScript, TLanguage.TypeScript]) and (Current = #96) then
    ScanDelimited(#96, TSyntaxTokenKind.StringLiteral, 1, TMultilineToken.TemplateString)
  else if CharInSet(Current, [#39, #34]) then
    ScanDelimited(Current, TSyntaxTokenKind.StringLiteral, 1)
  else if CharInSet(Current, Digits) then
    ScanNumber
  else if (FLanguage = TLanguage.Css) and CharInSet(Current, IdentifierStartCharacters + ['-', '@']) then
    ScanCssIdentifier(Current = '@')
  else if CharInSet(Current, IdentifierStartCharacters) then
    ScanIdentifier
  else
    AddPlainCharacter;
end;

function TChatSyntaxScanner.IsKeyword(const Identifier: string): Boolean;
begin
  case FLanguage of
    TLanguage.Python:
      Result := MatchStr(Identifier, ['and', 'as', 'assert', 'async', 'await', 'break',
          'class', 'continue', 'def', 'del', 'elif', 'else', 'except', 'False', 'finally',
          'for', 'from', 'global', 'if', 'import', 'in', 'is', 'lambda', 'None', 'nonlocal',
          'not', 'or', 'pass', 'raise', 'return', 'True', 'try', 'while', 'with', 'yield']);
    TLanguage.JavaScript, TLanguage.TypeScript:
      Result := MatchStr(Identifier, ['async', 'await', 'break', 'case', 'catch', 'class',
          'const', 'continue', 'debugger', 'default', 'delete', 'do', 'else', 'export', 'extends',
          'false', 'finally', 'for', 'function', 'if', 'import', 'in', 'instanceof', 'let',
          'new', 'null', 'of', 'return', 'super', 'switch', 'this', 'throw', 'true', 'try',
          'typeof', 'undefined', 'var', 'void', 'while', 'with', 'yield']) or
        ((FLanguage = TLanguage.TypeScript) and MatchStr(Identifier, ['abstract', 'any',
            'as', 'asserts', 'boolean', 'declare', 'enum', 'implements', 'infer', 'interface',
            'is', 'keyof', 'module', 'namespace', 'never', 'number', 'object', 'private',
            'protected', 'public', 'readonly', 'satisfies', 'static', 'string', 'type', 'unknown']));
  else
    Result := False;
  end;
end;

constructor TChatSyntaxHighlighter.Create(Language: TLanguage);
begin
  inherited Create;
  FLanguage := Language;
end;

function TChatSyntaxHighlighter.InitialState: Integer;
begin
  Result := THighlighterRegistry.DefaultState;
end;

function TChatSyntaxHighlighter.TokenizeLine(const Line: string; const State: Integer): TSyntaxLine;
begin
  var Scanner := TChatSyntaxScanner.Create(Line, State);
  try
    Scanner.FLanguage := FLanguage;
    Result := Scanner.Scan;
  finally
    Scanner.Free;
  end;
end;

procedure RegisterSyntax(const Highlighter: IMarkdownSyntaxHighlighter; const Languages: array of string);
begin
  for var Language in Languages do
    THighlighterRegistry.Register(Language, Highlighter);
end;

initialization
  RegisterSyntax(TChatSyntaxHighlighter.Create(TLanguage.Python), ['python', 'py', 'python3']);
  RegisterSyntax(TChatSyntaxHighlighter.Create(TLanguage.JavaScript), ['javascript', 'js', 'mjs', 'cjs', 'jsx']);
  RegisterSyntax(TChatSyntaxHighlighter.Create(TLanguage.TypeScript), ['typescript', 'ts', 'tsx']);
  RegisterSyntax(TChatSyntaxHighlighter.Create(TLanguage.Css), ['css', 'text/css']);
  RegisterSyntax(TXmlSyntaxHighlighter.Create, ['html', 'htm', 'xhtml', 'svg']);
  RegisterSyntax(TPascalSyntaxHighlighter.Create, ['delphi', 'objectpascal', 'pas']);

end.


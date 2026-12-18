{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  Tokenizer/Parser objects.
}
unit lpparser;

{$I lape.inc}

interface

uses
  Classes, SysUtils,
  lptypes;

type
  EParserToken = (
    //General
    tk_NULL,
    tk_Unknown,
    tk_Identifier,
    tk_Comment,
    tk_Directive,
    tk_WhiteSpace,
    tk_NewLine,

    //Keywords
    tk_kw_At,
    tk_kw_Array,
    tk_kw_Begin,
    tk_kw_Case,
    tk_kw_Const,
    tk_kw_ConstRef,
    tk_kw_Deprecated,
    tk_kw_Do,
    tk_kw_DownTo,
    tk_kw_Else,
    tk_kw_End,
    tk_kw_Enum,
    tk_kw_Except,
    tk_kw_Experimental,
    tk_kw_External,
    tk_kw_Finally,
    tk_kw_For,
    tk_kw_Forward,
    tk_kw_Function,
    tk_kw_If,
    {$IFDEF Lape_PascalLabels}tk_kw_Label,{$ENDIF}
    tk_kw_Of,
    tk_kw_Object,
    tk_kw_Operator,
    tk_kw_Out,
    tk_kw_Overload,
    tk_kw_Override,
    tk_kw_Packed,
    tk_kw_Private,
    tk_kw_Procedure,
    tk_kw_Program,
    tk_kw_Property,
    tk_kw_Record,
    tk_kw_Repeat,
    tk_kw_Set,
    tk_kw_Static,
    tk_kw_Strict,
    tk_kw_Then,
    tk_kw_To,
    tk_kw_Try,
    tk_kw_Type,
    tk_kw_Union,
    tk_kw_UnImplemented,
    tk_kw_Until,
    tk_kw_Var,
    tk_kw_While,
    tk_kw_With,

    //Operators
    //Same order as lptypes.EOperator
    tk_cmp_Equal,
    tk_cmp_GreaterThan,
    tk_cmp_GreaterThanOrEqual,
    tk_cmp_LessThan,
    tk_cmp_LessThanOrEqual,
    tk_cmp_NotEqual,

    tk_op_Addr,
    tk_op_AND,
    tk_op_Assign,
    tk_op_AssignDiv,
    tk_op_AssignMinus,
    tk_op_AssignMul,
    tk_op_AssignPlus,
    tk_op_Deref,
    tk_op_DIV,
    tk_op_Divide,
    tk_op_Dot,
    tk_op_IN,
    tk_op_IS,
    tk_op_Index,
    tk_op_Minus,
    tk_op_MOD,
    tk_op_Multiply,
    tk_op_NOT,
    tk_op_OR,
    tk_op_Plus,
    tk_op_Power,
    tk_op_SHL,
    tk_op_SHR,
    tk_op_XOR,

    //Symbols
    tk_sym_BracketClose,
    //tk_sym_BracketOpen,  = tk_op_Index,
    //tk_sym_Caret,        = tk_op_Deref,
    tk_sym_Colon,
    tk_sym_Comma,
    //tk_sym_Dot,          = tk_op_Dot,
    tk_sym_DotDot,
    //tk_sym_Equals,       = tk_cmp_Equal,
    tk_sym_ParenthesisClose,
    tk_sym_ParenthesisOpen,
    tk_sym_SemiColon,

    //Types
    tk_typ_Float,
    tk_typ_Integer,
    tk_typ_Integer_Hex,
    tk_typ_Integer_Bin,
    tk_typ_String,
    tk_typ_HereString,
    tk_typ_Char
  );

  EParserTokenSet = set of EParserToken;

  PTokenizerState = ^TTokenizerState;
  TTokenizerState = record
    TokStart, Pos: Integer;
    LastTok, Tok: EParserToken;
    InPeek: Boolean;
    DocPos: TDocPos;
  end;

  TLapeTokenizerBase = class;
  TLapeParseDirective = function(Sender: TLapeTokenizerBase): Boolean of object;
  TLapeHandleDirective = function(Sender: TLapeTokenizerBase; Directive, Argument: lpString): Boolean of object;

  TLapeKeyword = record
    Keyword: lpString;
    Token: EParserToken;
  end;

  TLapeTokenizerBase = class(TLapeBaseDeclClass)
  protected
    FFileName: lpString;
    FFileNameRelative: lpString;
    FLastTok: EParserToken;
    FTok: EParserToken;
    FTokStart: Integer;
    FPos: Integer;
    FDocPos: TDocPos;
    FLen: Integer;
    FInPeek: Boolean;
    // The document's first char. Its FLen chars are followed by a #0
    FChars: PlpChar;

    FOnParseDirective: TLapeParseDirective;
    FOnHandleDirective: TLapeHandleDirective;

    function Compare(const Key: lpString): Boolean; virtual; abstract;
    function Identify: EParserToken; virtual;
    function HandleDirective: Boolean; virtual;

    function setTok(ATok: EParserToken): EParserToken; virtual;
    function getTokString: lpString; virtual; abstract;
    function getTokUInt64: UInt64; virtual;
    function getTokFloat: lpFloat; virtual;
    function getTokChar: lpChar; virtual;
    function getTokLen: Integer; virtual;
    procedure setPos(APos: Integer); virtual;
    function getDocPos: TDocPos; override;
  public
    RelativeFileNames: Boolean;
    NullPos: TDocPos;

    constructor Create(AFileName: lpString = ''); reintroduce; virtual;
    procedure Reset(ClearDoc: Boolean = False); virtual;
    function getState: Pointer; virtual;
    procedure setState(const State: Pointer; DoFreeState: Boolean = True); virtual;
    procedure freeState(const State: Pointer); virtual;
    function tempRollBack: EParserToken; virtual;

    function Next: EParserToken; virtual;
    function NextNoWhiteSpace: EParserToken; virtual;
    function NextNoJunk: EParserToken; virtual;
    function Peek: EParserToken; virtual;
    function PeekNoWhiteSpace: EParserToken; virtual;
    function PeekNoJunk: EParserToken; virtual;
    function Expect(Token: EParserToken; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken; overload; virtual;
    function Expect(Tokens: EParserTokenSet; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken; overload; virtual;

    property FileName: lpString read FFileName write FFileName;
    property LastTok: EParserToken read FLastTok;
    property Tok: EParserToken read FTok;
    property TokString: lpString read getTokString;
    property TokUInt64: UInt64 read getTokUInt64;
    property TokFloat: lpFloat read getTokFloat;
    property TokChar: lpChar read getTokChar;
    property TokStart: Integer read FTokStart;
    property TokLen: Integer read getTokLen;
    property Pos: Integer read FPos write setPos;
    property Len: Integer read FLen;
    property InPeek: Boolean read FInPeek;
    property OnParseDirective: TLapeParseDirective read FOnParseDirective write FOnParseDirective;
    property OnHandleDirective: TLapeHandleDirective read FOnHandleDirective write FOnHandleDirective;
  end;

  TLapeTokenizerString = class(TLapeTokenizerBase)
  protected
    FDoc: lpString;
    function Compare(const Key: lpString): Boolean; override;
    function getTokString: lpString; override;
    procedure setDoc(const ADoc: lpString); virtual;
  public
    procedure Reset(ClearDoc: Boolean = False); override;
    constructor Create(ADoc: lpString; AFileName: lpString = ''); reintroduce; virtual;
    property Doc: lpString read FDoc write setDoc;
  end;

  TLapeTokenizerFile = class(TLapeTokenizerString)
  public
    constructor Create(AFileName: UnicodeString = ''; AEncoding:TEncoding = nil); reintroduce; overload; virtual;
    constructor Create(AFileName: AnsiString = ''; AEncoding:TEncoding = nil); reintroduce; overload; virtual;
  end;

const
  tk_sym_BracketOpen = tk_op_Index;
  tk_sym_Caret = tk_op_Deref;
  tk_sym_Dot = tk_op_Dot;
  tk_sym_Equals = tk_cmp_Equal;

  TokWhiteSpace = [tk_WhiteSpace, tk_NewLine];
  TokJunk = TokWhiteSpace + [tk_Comment, tk_Directive];

  ParserToken_FirstOperator = tk_cmp_Equal;
  ParserToken_LastOperator = tk_op_XOR;
  ParserToken_Operators = [ParserToken_FirstOperator..ParserToken_LastOperator];
  ParserToken_Keywords = [tk_kw_Array..tk_kw_With];
  ParserToken_Symbols = [tk_sym_BracketClose..tk_sym_SemiColon];
  ParserToken_Types = [tk_typ_Float..tk_typ_Char];
  ParserToken_Hints = [tk_kw_Deprecated, tk_kw_Experimental, tk_kw_UnImplemented];

  // Keywords grouped by first letter, so a word is compared against only a few.
  Lape_Keywords: array['A'..'Z'] of array of TLapeKeyword = (
    // A
    (
      (Keyword: 'AND';           Token: tk_op_AND),
      (Keyword: 'ARRAY';         Token: tk_kw_Array),
      (Keyword: 'AT';            Token: tk_kw_At)
    ),
    // B
    (
      (Keyword: 'BEGIN';         Token: tk_kw_Begin)
    ),
    // C
    (
      (Keyword: 'CASE';          Token: tk_kw_Case),
      (Keyword: 'CONST';         Token: tk_kw_Const),
      (Keyword: 'CONSTREF';      Token: tk_kw_ConstRef)
    ),
    // D
    (
      (Keyword: 'DEPRECATED';    Token: tk_kw_Deprecated),
      (Keyword: 'DIV';           Token: tk_op_DIV),
      (Keyword: 'DO';            Token: tk_kw_Do),
      (Keyword: 'DOWNTO';        Token: tk_kw_DownTo)
    ),
    // E
    (
      (Keyword: 'ELSE';          Token: tk_kw_Else),
      (Keyword: 'END';           Token: tk_kw_End),
      (Keyword: 'ENUM';          Token: tk_kw_Enum),
      (Keyword: 'EXCEPT';        Token: tk_kw_Except),
      (Keyword: 'EXPERIMENTAL';  Token: tk_kw_Experimental),
      (Keyword: 'EXTERNAL';      Token: tk_kw_External)
    ),
    // F
    (
      (Keyword: 'FINALLY';       Token: tk_kw_Finally),
      (Keyword: 'FOR';           Token: tk_kw_For),
      (Keyword: 'FORWARD';       Token: tk_kw_Forward),
      (Keyword: 'FUNCTION';      Token: tk_kw_Function)
    ),
    // G
    (),
    // H
    (),
    // I
    (
      (Keyword: 'IF';            Token: tk_kw_If),
      (Keyword: 'IN';            Token: tk_op_IN),
      (Keyword: 'IS';            Token: tk_op_IS)
    ),
    // J
    (),
    // K
    (),
    // L
    (
      {$IFDEF Lape_PascalLabels}
      (Keyword: 'LABEL';         Token: tk_kw_Label)
      {$ENDIF}
    ),
    // M
    (
      (Keyword: 'MOD';           Token: tk_op_MOD)
    ),
    // N
    (
      (Keyword: 'NOT';           Token: tk_op_NOT)
    ),
    // O
    (
      (Keyword: 'OBJECT';        Token: tk_kw_Object),
      (Keyword: 'OF';            Token: tk_kw_Of),
      (Keyword: 'OPERATOR';      Token: tk_kw_Operator),
      (Keyword: 'OR';            Token: tk_op_OR),
      (Keyword: 'OUT';           Token: tk_kw_Out),
      (Keyword: 'OVERLOAD';      Token: tk_kw_Overload),
      (Keyword: 'OVERRIDE';      Token: tk_kw_Override)
    ),
    // P
    (
      (Keyword: 'PACKED';        Token: tk_kw_Packed),
      (Keyword: 'PRIVATE';       Token: tk_kw_Private),
      (Keyword: 'PROCEDURE';     Token: tk_kw_Procedure),
      (Keyword: 'PROGRAM';       Token: tk_kw_Program),
      (Keyword: 'PROPERTY';      Token: tk_kw_Property)
    ),
    // Q
    (),
    // R
    (
      (Keyword: 'RECORD';        Token: tk_kw_Record),
      (Keyword: 'REPEAT';        Token: tk_kw_Repeat)
    ),
    // S
    (
      (Keyword: 'SET';           Token: tk_kw_Set),
      (Keyword: 'SHL';           Token: tk_op_SHL),
      (Keyword: 'SHR';           Token: tk_op_SHR),
      (Keyword: 'STATIC';        Token: tk_kw_Static),
      (Keyword: 'STRICT';        Token: tk_kw_Strict)
    ),
    // T
    (
      (Keyword: 'THEN';          Token: tk_kw_Then),
      (Keyword: 'TO';            Token: tk_kw_To),
      (Keyword: 'TRY';           Token: tk_kw_Try),
      (Keyword: 'TYPE';          Token: tk_kw_Type)
    ),
    // U
    (
      (Keyword: 'UNIMPLEMENTED'; Token: tk_kw_UnImplemented),
      (Keyword: 'UNION';         Token: tk_kw_Union),
      (Keyword: 'UNTIL';         Token: tk_kw_Until)
    ),
    // V
    (
      (Keyword: 'VAR';           Token: tk_kw_Var)
    ),
    // W
    (
      (Keyword: 'WHILE';         Token: tk_kw_While),
      (Keyword: 'WITH';          Token: tk_kw_With)
    ),
    // X
    (
      (Keyword: 'XOR';           Token: tk_op_XOR)
    ),
    // Y
    (),
    // Z
    ()
  );

  OperatorAssociative: array[EOperator] of EOperatorAssociative = (
    assocNone,                          //op_Unkown

    assocLeft,                          //op_cmp_Equal
    assocLeft,                          //op_cmp_GreaterThan
    assocLeft,                          //op_cmp_GreaterThanOrEqual
    assocLeft,                          //op_cmp_LessThan
    assocLeft,                          //op_cmp_LessThanOrEqual
    assocLeft,                          //op_cmp_NotEqual

    assocRight,                         //op_Addr
    assocLeft,                          //op_AND
    assocRight,                         //op_Assign
    assocRight,                         //op_AssignDiv
    assocRight,                         //op_AssignMinus
    assocRight,                         //op_AssignMul
    assocRight,                         //op_AssignPlus
    assocLeft,                          //op_Deref
    assocLeft,                          //op_DIV
    assocLeft,                          //op_Divide
    assocLeft,                          //op_Dot
    assocLeft,                          //op_IN
    assocLeft,                          //op_IS
    assocLeft,                          //op_Index
    assocLeft,                          //op_Minus
    assocLeft,                          //op_MOD
    assocLeft,                          //op_Multiply
    assocRight,                         //op_NOT
    assocLeft,                          //op_OR
    assocLeft,                          //op_Plus
    assocRight,                         //op_Power
    assocLeft,                          //op_SHL
    assocLeft,                          //op_SHR
    assocLeft,                          //op_XOR

    assocRight,                         //op_UnaryMinus
    assocRight                          //op_UnaryPlus
  );

  OperatorPrecedence: array[EOperator] of Byte = (
    0,                                  //op_Unkown

    7,                                  //op_cmp_Equal
    7,                                  //op_cmp_GreaterThan
    7,                                  //op_cmp_GreaterThanOrEqual
    7,                                  //op_cmp_LessThan
    7,                                  //op_cmp_LessThanOrEqual
    7,                                  //op_cmp_NotEqual

    2,                                  //op_Addr
    5,                                  //op_AND
    8,                                  //op_Assign
    8,                                  //op_AssignDiv
    8,                                  //op_AssignMinus
    8,                                  //op_AssignMul
    8,                                  //op_AssignPlus
    1,                                  //op_Deref
    5,                                  //op_DIV
    5,                                  //op_Divide
    1,                                  //op_Dot
    7,                                  //op_IN
    7,                                  //op_IS
    1,                                  //op_Index
    6,                                  //op_Minus
    5,                                  //op_MOD
    5,                                  //op_Multiply
    3,                                  //op_NOT
    6,                                  //op_OR
    6,                                  //op_Plus
    4,                                  //op_Power
    5,                                  //op_SHL
    5,                                  //op_SHR
    6,                                  //op_XOR

    3,                                  //op_UnaryMinus
    3                                   //op_UnaryPlus
  );

{$IF NOT DECLARED(FormatSettings)}
  var FormatSettings: TFormatSettings
    {$IF DECLARED(DefaultFormatSettings)}
    absolute DefaultFormatSettings
    {$ELSE}
    {$DEFINE LoadDefaultFormatSettings}
    {$IFEND};
{$IFEND}

function LapeTokenToString(Token: EParserToken): lpString;
function ParserTokenToOperator(Token: EParserToken): EOperator;
function FloatToStrDot(Value: Extended): string;
function StrToFloatDot(const Str: string): Extended;
function StrToFloatDotDef(const Str: string; Default: Extended): Extended;
// The smallest whole number type that Str, a number, fits in: signed when either would do, UInt64 when it's too big
// for Int64.
function DetermineIntType(const Str: lpString): ELapeBaseType; overload;
// The smallest integer type that holds Value.
function DetermineIntType(Value: Int64): ELapeBaseType; overload;
// The whole number type of Size bytes.
function DetermineIntType(Size: Integer; Signed: Boolean): ELapeBaseType; overload;

implementation

uses
  typinfo, Math,
  lpmessages;

{$IFDEF Delphi}
  {$WARN WIDECHAR_REDUCED OFF}
{$ENDIF}

var
  LapeFormatSettings: TFormatSettings;

function LapeTokenToString(Token: EParserToken): lpString;
begin
  Result := lpString(getEnumName(TypeInfo(EParserToken), Ord(Token)));
  if (Token in ParserToken_Symbols + ParserToken_Types) then
    Delete(Result, 1, 7)
  else if (Token in ParserToken_Keywords) then
    Delete(Result, 1, 6)
  else
    Delete(Result, 1, 3);
end;

function ParserTokenToOperator(Token: EParserToken): EOperator;
begin
  if (not (Token in ParserToken_Operators)) then
    Result := op_Unknown
  else
    Result := EOperator(Integer(Token) - Integer(ParserToken_FirstOperator) + 1);
end;

function FloatToStrDot(Value: Extended): string;
begin
  Result := FloatToStr(Value, LapeFormatSettings);
end;

function StrToFloatDot(const Str: string): Extended;
begin
  Result := StrToFloat(Str, LapeFormatSettings);
end;

function StrToFloatDotDef(const Str: string; Default: Extended): Extended;
begin
  Result := StrToFloatDef(Str, Default, LapeFormatSettings);
end;

function DetermineIntType(const Str: lpString): ELapeBaseType;
var
  i: Int64;
begin
  if (Str = '') then
    Exit(ltUnknown);
  if (not TryStrToInt64(Str, i)) then
    Exit(ltUInt64);

  Result := DetermineIntType(i);
end;

function DetermineIntType(Value: Int64): ELapeBaseType;
begin
  if (Value < 0) then
  begin
         if (Value >= Low(Int8))  then Result := ltInt8
    else if (Value >= Low(Int16)) then Result := ltInt16
    else if (Value >= Low(Int32)) then Result := ltInt32
    else                               Result := ltInt64;
  end else
  begin
         if (Value <= High(Int8))   then Result := ltInt8
    else if (Value <= High(UInt8))  then Result := ltUInt8
    else if (Value <= High(Int16))  then Result := ltInt16
    else if (Value <= High(UInt16)) then Result := ltUInt16
    else if (Value <= High(Int32))  then Result := ltInt32
    else if (Value <= High(UInt32)) then Result := ltUInt32
    else                                 Result := ltInt64;
  end;
end;

function DetermineIntType(Size: Integer; Signed: Boolean): ELapeBaseType;
begin
  case Size of
    SizeOf(Int8):  if Signed then Result := ltInt8  else Result := ltUInt8;
    SizeOf(Int16): if Signed then Result := ltInt16 else Result := ltUInt16;
    SizeOf(Int32): if Signed then Result := ltInt32 else Result := ltUInt32;
    SizeOf(Int64): if Signed then Result := ltInt64 else Result := ltUInt64;
    else Result := ltUnknown;
  end;
end;

function TLapeTokenizerBase.Identify: EParserToken;
var
  CommentLevel: Integer;

  // Counts the line ends in the token, for one that can span lines. #13#10 is one line end.
  procedure CountLines;
  var
    i: Integer;
  begin
    for i := FTokStart to FPos - 1 do
      if (FChars[i] = #10) or ((FChars[i] = #13) and (FChars[i + 1] <> #10)) then
        Inc(FDocPos.Line);
  end;

  function Alpha: EParserToken; {$IFDEF FPC}inline;{$ENDIF}
  var
    Start: Integer;
    Letter: AnsiChar;
    i, j, Len: Integer;
  begin
    Start := FPos;
    while (FChars[FPos + 1] in ['0'..'9', 'A'..'Z', '_', 'a'..'z']) do
      Inc(FPos);

    // Compared without case: keywords are in capitals.
    Len := (FPos - Start) + 1;
    Letter := AnsiChar(UpCase(FChars[Start]));
    if (Letter in ['A'..'Z']) then
      for i := 0 to High(Lape_Keywords[Letter]) do
        with Lape_Keywords[Letter][i] do
          if (Length(Keyword) = Len) then
          begin
            j := 1;
            while (j < Len) and (UpCase(FChars[Start + j]) = Keyword[j + 1]) do
              Inc(j);
            if (j = Len) then
              Exit(setTok(Token));
          end;

    Result := setTok(tk_Identifier);
  end;

begin
  FTokStart := FPos;

  case FChars[FPos] of
    #0: Result := setTok(tk_NULL);
    #9, #32:
      begin
        while (FChars[FPos + 1] in [#9, #32]) do
          Inc(FPos);
        Result := setTok(tk_WhiteSpace);
      end;
    #10: Result := setTok(tk_NewLine);
    #13:
      begin
        if (FChars[FPos + 1] = #10) then
          Inc(FPos);
        Result := setTok(tk_NewLine);
      end;

    //Compare Operators
    '=': Result := setTok(tk_sym_Equals);
    '>':
      begin
        if (FChars[FPos + 1] = '=') then
        begin
          Result := setTok(tk_cmp_GreaterThanOrEqual);
          Inc(FPos);
        end
        else
          Result := setTok(tk_cmp_GreaterThan);
      end;
    '<':
      begin
        case FChars[FPos + 1] of
          '=':
            begin
              Result := setTok(tk_cmp_LessThanOrEqual);
              Inc(FPos);
            end;
          '>':
            begin
              Result := setTok(tk_cmp_NotEqual);
              Inc(FPos);
            end;
          else
            Result := setTok(tk_cmp_LessThan);
        end;
      end;

    //Operators
    ':':
      begin
        if (FChars[FPos + 1] = '=') then
        begin
          Result := setTok(tk_op_Assign);
          Inc(FPos);
        end
        else
          Result := setTok(tk_sym_Colon);
      end;

    {Divide, Comment, AssignDiv}
    '/':
      case FChars[FPos + 1] of
        '/':
          begin
            Inc(FPos);
            while (not (FChars[FPos + 1] in [#13, #10, #0])) do
              Inc(FPos);
            Result := setTok(tk_Comment);
          end;
        '=':
          begin
            Result := setTok(tk_op_AssignDiv);
            Inc(FPos);
          end;
        else
          Result := setTok(tk_op_Divide);
      end;

    {Minus, AssignMinus}
    '-':
      if (FChars[FPos + 1] = '=') then
      begin
        Result := setTok(tk_op_AssignMinus);
        Inc(FPos);
      end else
        Result := setTok(tk_op_Minus);

    {Multiply, Power, AssignMul}
    '*':
      case FChars[FPos + 1] of
        '*':
          begin
            Inc(FPos);
            Result := setTok(tk_op_Power);
          end;
        '=':
          begin
            Result := setTok(tk_op_AssignMul);
            Inc(FPos);
          end;
        else
          Result := setTok(tk_op_Multiply);
      end;

    {Plus, AssignPlus}
    '+':
      if (FChars[FPos + 1] = '=') then
      begin
        Result := setTok(tk_op_AssignPlus);
        Inc(FPos);
      end else
        Result := setTok(tk_op_Plus);

    '@': Result := setTok(tk_op_Addr);
    '^': Result := setTok(tk_sym_Caret);

    //Symbols
    ']': Result := setTok(tk_sym_BracketClose);
    '[': Result := setTok(tk_sym_BracketOpen);
    ',': Result := setTok(tk_sym_Comma);
    '.':
      if (FChars[FPos + 1] = '.') then
      begin
        Inc(FPos);
        Result := setTok(tk_sym_DotDot);
      end
      else
        Result := setTok(tk_op_Dot);

    ')': Result := setTok(tk_sym_ParenthesisClose);
    '(':
      if (FChars[FPos + 1] = '*') then
      begin
        CommentLevel := 0;

        repeat
          if (FChars[FPos] = '(') and (FChars[FPos + 1] = '*') then
            Inc(CommentLevel);
          if (FChars[FPos] = '*') and (FChars[FPos + 1] = ')') then
            Dec(CommentLevel);

          Inc(FPos);
        until (FChars[FPos] = #0) or (CommentLevel = 0);

        if (FChars[FPos] = #0) then
          LapeExceptionFmt(lpeUnClosedComment, [], [Self]);
        CountLines();

        Result := setTok(tk_Comment);
      end else
        Result := setTok(tk_sym_ParenthesisOpen);

    ';': Result := setTok(tk_sym_SemiColon);
    '{':
      begin
        Inc(FPos);
        if (FChars[FPos] = '$') then
        begin
          Result := setTok(tk_Directive);
          if (not HandleDirective()) then
            LapeExceptionFmt(lpeUnknownDirective, [], [Self]);
        end else
        begin
          CommentLevel := 1;

          while (FChars[FPos] <> #0) do
          begin
            case FChars[FPos] of
              '{': Inc(CommentLevel);
              '}':
                begin
                  Dec(CommentLevel);
                  if (CommentLevel = 0) then
                    Break;
                end;
            end;

            Inc(FPos);
          end;

          if (FChars[FPos] = #0) then
            LapeExceptionFmt(lpeUnClosedComment, [], [Self]);
          CountLines();

          Result := setTok(tk_Comment);
        end;
      end;

    //Integer and Float
    '0'..'9':
      begin
        while (FChars[FPos + 1] in ['0'..'9', '_']) do
          Inc(FPos);

        if (FChars[FPos + 1] <> '.') or (not (FChars[FPos + 2] in ['0'..'9'])) then
          Result := setTok(tk_typ_Integer)
        else
        begin
          Inc(FPos, 2);
          while (FChars[FPos + 1] in ['0'..'9', '_']) do
            Inc(FPos);
          if (FChars[FPos + 1] in ['e', 'E']) and (FChars[FPos + 2] in ['+', '-']) and (FChars[FPos + 3] in ['0'..'9']) then
          begin
            Inc(FPos, 3);
            while (FChars[FPos + 1] in ['0'..'9', '_']) do
              Inc(FPos);
          end;

          Result := setTok(tk_typ_Float);
        end;
      end;
    '$':
      if (FChars[FPos + 1] in ['0'..'9', 'A'..'F', 'a'..'f']) then
      begin
        Inc(FPos);
        while (FChars[FPos + 1] in ['0'..'9', 'A'..'F', 'a'..'f', '_']) do
          Inc(FPos);
        Result := setTok(tk_typ_Integer_Hex);
      end
      else
        Result := setTok(tk_Unknown);
    '%':
      if (FChars[FPos + 1] in ['0'..'1']) then
      begin
        Inc(FPos);
        while (FChars[FPos + 1] in ['0'..'1', '_']) do
          Inc(FPos);
        Result := setTok(tk_typ_Integer_Bin);
      end
      else
        Result := setTok(tk_Unknown);
    'A'..'Z', '_', 'a'..'z': Result := Alpha();
    #34: //heredoc string
      begin
        Inc(FPos);
        while (not (FChars[FPos] in [#34, #0])) do
          Inc(FPos);
        if (FChars[FPos] = #0) then
          LapeExceptionFmt(lpeErrorScanningString, ['EOF'], [Self]);
        CountLines();
        Result := setTok(tk_typ_HereString);
      end;
    #39:
      begin
        Inc(FPos);
        while (not (FChars[FPos] in [#39, #0, #13, #10])) do
          Inc(FPos);
        if (FChars[FPos] <> #39) then
          LapeExceptionFmt(lpeErrorScanningString, ['EOL'], [Self]);
        Result := setTok(tk_typ_String);
      end;
    '#':
      begin
        Inc(FPos);
        case FChars[FPos] of
          '0'..'9':
            begin
              while (FChars[FPos + 1] in ['0'..'9']) do
                Inc(FPos);
              Result := setTok(tk_typ_Char);
            end;
          '$':
            begin
              if (FChars[FPos + 1] in ['0'..'9', 'A'..'F', 'a'..'f']) then
              begin
                Inc(FPos);
                while (FChars[FPos + 1] in ['0'..'9', 'A'..'F', 'a'..'f']) do
                  Inc(FPos);
                Result := setTok(tk_typ_Char);
              end
              else
                Result := setTok(tk_Unknown);
            end;
          else
            Result := setTok(tk_Unknown);
        end;
      end;
    else
      Result := setTok(tk_Unknown);
  end;

end;

function TLapeTokenizerBase.HandleDirective: Boolean;
var
  Directive, Argument: lpString;

  // Moves FPos to the last char before the directive's closing }, past any nested {}.
  procedure SkipArgument;
  var
    Depth: Integer;
  begin
    Depth := 1;
    while (FChars[FPos + 1] <> #0) and ((Depth > 1) or (FChars[FPos + 1] <> '}')) do
    begin
      Inc(FPos);

      case FChars[FPos] of
        '{': Inc(Depth);
        '}': Dec(Depth);
        #10, #13:
          begin
            if (FChars[FPos] = #13) and (FChars[FPos + 1] = #10) then
              Inc(FPos);
            Inc(FDocPos.Line);
          end;
      end;
    end;
  end;

begin
  try
    if ({$IFNDEF FPC}@{$ENDIF}FOnParseDirective <> nil) then
      if FOnParseDirective(Self) then
        Exit(True);

    if ({$IFNDEF FPC}@{$ENDIF}FOnHandleDirective <> nil) then
    begin
      Next();
      Expect([tk_Identifier] + ParserToken_Keywords, False, False);
      Directive := TokString;

      NextNoWhiteSpace();
      if (FChars[FPos] in ['}', #0]) then
        Argument := ''
      else
      begin
        SkipArgument();
        Argument := TokString;
        Inc(FPos);
      end;

      if FOnHandleDirective(Self, Directive, Argument) then
        Exit(True);
    end
    else
      SkipArgument();

    Result := False;
  finally
    if (FChars[FPos] <> '}') then
      LapeExceptionFmt(lpeExpectedOther, [LapeTokenToString(FTok), '}'], DocPos);
  end;
end;

function TLapeTokenizerBase.setTok(ATok: EParserToken): EParserToken;
begin
  FLastTok := FTok;
  FTok := ATok;
  Result := ATok;
end;

function TLapeTokenizerBase.getTokUInt64: UInt64;
var
  Str: lpString;
  p, Last: PlpChar;
  Digit: UInt32;
begin
  Result := 0;
  Str := getTokString();
  if (Str = '') then
    Exit;

  p := PlpChar(Str);
  Last := p + Length(Str) - 1;
  if (FTok in [tk_typ_Integer_Hex, tk_typ_Integer_Bin]) then
    Inc(p); // Skip $ or %

  while (p <= Last) do
  begin
    if (p^ <> '_') then
    begin
      case FTok of
        tk_typ_Integer_Hex:
          begin
            case p^ of
              '0'..'9': Digit := Ord(p^) - Ord('0');
              'A'..'F': Digit := Ord(p^) - Ord('A') + 10;
              else      Digit := Ord(p^) - Ord('a') + 10;
            end;
            if (Result shr 60 <> 0) then
              LapeExceptionFmt(lpeIntegerTooLarge, [Str], DocPos);
            Result := (Result shl 4) or Digit;
          end;
        tk_typ_Integer_Bin:
          begin
            if (Result shr 63 <> 0) then
              LapeExceptionFmt(lpeIntegerTooLarge, [Str], DocPos);
            Result := (Result shl 1) or UInt64(Ord(p^) - Ord('0'));
          end;
        else
          begin
            Digit := Ord(p^) - Ord('0');
            if (Result > (High(UInt64) - Digit) div 10) then
              LapeExceptionFmt(lpeIntegerTooLarge, [Str], DocPos);
            Result := Result * 10 + Digit;
          end;
      end;
    end;
    Inc(p);
  end;
end;

function TLapeTokenizerBase.getTokFloat: lpFloat;
var
  Str: lpString;
  Code: Integer;
  Mask: TFPUExceptionMask;
begin
  Str := getTokString();
  if (System.Pos('_', Str) > 0) then
    Str := StringReplace(string(Str), '_', '', [rfReplaceAll]);

  Mask := SetExceptionMask([exInvalidOp, exDenormalized, exZeroDivide, exOverflow, exUnderflow, exPrecision]);
  try
    Val(Str, Result, Code);
  finally
    ClearExceptions(False);
    SetExceptionMask(Mask);
  end;

  if (Code <> 0) or IsInfinite(Result) or IsNan(Result) then
    LapeExceptionFmt(lpeInvalidNumber, [getTokString()], DocPos);
end;

function TLapeTokenizerBase.getTokChar: lpChar;
var
  Str: lpString;
  p, Last: PlpChar;
  Code, Digit: UInt32;
begin
  Code := 0;
  Str := getTokString();
  p := PlpChar(Str) + 1; // Skip the #.
  Last := PlpChar(Str) + Length(Str) - 1;

  if (p <= Last) and (p^ = '$') then
  begin
    Inc(p);
    while (p <= Last) do
    begin
      case p^ of
        '0'..'9': Digit := Ord(p^) - Ord('0');
        'A'..'F': Digit := Ord(p^) - Ord('A') + 10;
        else      Digit := Ord(p^) - Ord('a') + 10;
      end;
      Code := (Code shl 4) or Digit;
      if (Code > Ord(High(lpChar))) then
        LapeExceptionFmt(lpeInvalidCharacter, [Str], DocPos);
      Inc(p);
    end;
  end else
    while (p <= Last) do
    begin
      Code := Code * 10 + UInt32(Ord(p^) - Ord('0'));
      if (Code > Ord(High(lpChar))) then
        LapeExceptionFmt(lpeInvalidCharacter, [Str], DocPos);
      Inc(p);
    end;

  Result := lpChar(Code);
end;

function TLapeTokenizerBase.getTokLen: Integer;
begin
  Result := FPos - FTokStart + 1;
end;

procedure TLapeTokenizerBase.setPos(APos: Integer);
begin
  Assert(APos >= 0);
  Assert(APos < FLen);

  FTokStart := APos;
  FPos := APos - 1;
  Next();
end;

function TLapeTokenizerBase.getDocPos: TDocPos;
begin
  Result.Line := FDocPos.Line + NullPos.Line;
  if (Integer(FDocPos.Col) > FTokStart) then
    Result.Col := 0
  else
    Result.Col := NullPos.Col + UInt32(FTokStart) - FDocPos.Col;
  if (FFileName <> '') then
  begin
    if RelativeFileNames then
      Result.FileName := FFileNameRelative
    else
      Result.FileName := FFileName;
  end else
    Result.FileName := NullPos.FileName;
end;

constructor TLapeTokenizerBase.Create(AFileName: lpString = '');
begin
  inherited Create();

  FFileName := AFileName;
  FFileNameRelative := ExtractRelativePath(IncludeTrailingPathDelimiter(GetCurrentDir()), FFileName);
  FOnParseDirective := nil;
  FOnHandleDirective := nil;

  NullPos := NullDocPos;
  with NullPos do
  begin
    Line := 1;
    Col := 1;
  end;

  Reset();
end;

procedure TLapeTokenizerBase.Reset(ClearDoc: Boolean = False);
begin
  FLastTok := tk_NULL;
  FTok := tk_NULL;
  FTokStart := 0;
  FPos := -1;
  FInPeek := False;
  FDocPos := NullDocPos;
  if ClearDoc then
    FLen := 0;
end;

function TLapeTokenizerBase.getState: Pointer;
begin
  New(PTokenizerState(Result));
  with PTokenizerState(Result)^ do
  begin
    TokStart := FTokStart;
    Pos := FPos;
    LastTok := FLastTok;
    Tok := FTok;
    InPeek := FInPeek;
    DocPos := FDocPos;
  end;
end;

procedure TLapeTokenizerBase.setState(const State: Pointer; DoFreeState: Boolean = True);
begin
  with PTokenizerState(State)^ do
  begin
    FTokStart := TokStart;
    FPos := Pos;
    FLastTok := LastTok;
    FTok := Tok;
    FInPeek := InPeek;
    FDocPos := DocPos;
  end;
  if DoFreeState then
    freeState(State);
end;

procedure TLapeTokenizerBase.freeState(const State: Pointer);
begin
  Dispose(PTokenizerState(State));
end;

function TLapeTokenizerBase.tempRollBack: EParserToken;
begin
  Result := FTok;
  FTok := FLastTok;
  FLastTok := tk_NULL;
  FPos := FTokStart - 1;
  FTokStart := FPos;
end;

function TLapeTokenizerBase.Next: EParserToken;
begin
  Inc(FPos);
  if (FTok = tk_NewLine) then
  begin
    FDocPos.Col := FPos;
    Inc(FDocPos.Line);
  end;

  if (FPos < 0) or (FPos >= FLen) then
    Result := setTok(tk_NULL)
  else
    Result := Identify();
end;

function TLapeTokenizerBase.NextNoWhiteSpace: EParserToken;
var
  PrevTok: EParserToken;
begin
  PrevTok := FTok;
  repeat
    Result := Next();
  until (not (Result in TokWhiteSpace));
  FLastTok := PrevTok;
end;

function TLapeTokenizerBase.NextNoJunk: EParserToken;
var
  PrevTok: EParserToken;
begin
  PrevTok := FTok;
  repeat
    Result := Next();
  until (not (Result in TokJunk));
  FLastTok := PrevTok;
end;

function TLapeTokenizerBase.Peek: EParserToken;
var
  OldSate: Pointer;
begin
  OldSate := getState();
  try
    FInPeek := True;
    Result := Next();
  finally
    setState(OldSate);
  end;
end;

function TLapeTokenizerBase.PeekNoWhiteSpace: EParserToken;
var
  OldState: Pointer;
begin
  OldState := getState();
  try
    FInPeek := True;
    Result := NextNoWhiteSpace();
  finally
    setState(OldState);
  end;
end;

function TLapeTokenizerBase.PeekNoJunk: EParserToken;
var
  OldState: Pointer;
begin
  OldState := getState();
  try
    FInPeek := True;
    Result := NextNoJunk();
  finally
    setState(OldState);
  end;
end;

function TLapeTokenizerBase.Expect(Token: EParserToken; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken;
begin
  if NextBefore then
    NextNoJunk();
  Result := FTok;
  if (FTok <> Token) then
    LapeExceptionFmt(lpeExpectedOther, [TokString, LapeTokenToString(Token)], DocPos);
  if NextAfter then
    NextNoJunk();
end;

function TLapeTokenizerBase.Expect(Tokens: EParserTokenSet; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken;
begin
  if NextBefore then
    NextNoJunk();
  Result := FTok;
  if (not (FTok in Tokens)) then
    LapeExceptionFmt(lpeUnexpectedToken, [LapeTokenToString(FTok)], DocPos);
  if NextAfter then
    NextNoJunk();
end;

function TLapeTokenizerString.Compare(const Key: lpString): Boolean;
var
  KeyLen: Integer;
begin
  KeyLen := Length(Key);
  if (FPos < 0) or (FPos >= FLen) or (FPos + KeyLen - 1 >= FLen) then
    Exit(False);

 Result := SameText(Key, Copy(FDoc, FPos + 1, KeyLen));
 if Result then
   FPos := FPos + KeyLen - 1
end;

function TLapeTokenizerString.getTokString: lpString;
begin
  if (FPos < 0) or (FPos >= FLen) then
    Result := ''
  else
    Result := Copy(FDoc, FTokStart + 1, FPos - FTokStart + 1);
end;

procedure TLapeTokenizerString.setDoc(const ADoc: lpString);
begin
  Reset(True);
  FDoc := ADoc;
  FLen := Length(FDoc);
  FChars := PlpChar(FDoc);
end;

procedure TLapeTokenizerString.Reset(ClearDoc: Boolean = False);
begin
  inherited;

  if ClearDoc then
  begin
    FDoc := '';
    FChars := PlpChar(FDoc);
  end;
end;

constructor TLapeTokenizerString.Create(ADoc: lpString; AFileName: lpString = '');
begin
  inherited Create(AFileName);

  FDoc := ADoc;
  FLen := Length(FDoc);
  FChars := PlpChar(FDoc);
end;

constructor TLapeTokenizerFile.Create(AFileName: UnicodeString = ''; AEncoding:TEncoding = nil);
var
  StrList: TStringList;
begin
  StrList := TStringList.Create();
  try
    if AEncoding=nil then
      StrList.LoadFromFile(string(AFileName), TEncoding.ANSI)
    else
      StrList.LoadFromFile(string(AFileName), AEncoding);
    inherited Create(lpString(StrList.Text), lpString(AFileName));
  finally
    StrList.Free();
  end;
end;

constructor TLapeTokenizerFile.Create(AFileName: AnsiString = ''; AEncoding:TEncoding = nil);
begin
  Create(UnicodeString(AFileName),AEncoding);
end;

initialization
  {$IFDEF LoadDefaultFormatSettings}
  GetLocaleFormatSettings(0, FormatSettings);
  {$ENDIF}

  LapeFormatSettings := FormatSettings;
  LapeFormatSettings.DecimalSeparator := '.';

end.


{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  Tokenizer/Parser objects.
}
unit lptokenizer;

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

  TLapeTokenizer = class;
  TLapeHandleDirective = function(Sender: TLapeTokenizer; Directive, Argument: lpString): Boolean of object;

  TLapeKeyword = record
    Keyword: lpString;
    Token: EParserToken;
  end;

  TLapeConditional = record
    Eval: Boolean;
    Pos: TDocPos;
  end;
  TLapeConditionalStack = {$IFDEF FPC}specialize{$ENDIF} TLapeStack<TLapeConditional>;

  // text being read
  TLapeTokenizerSource = record
    Doc: lpString;
    FileName: lpString;

    IsMacro: Boolean; // macro is reported where the macro was used
    Pos: Integer;
    TokStart: Integer;
    Tok: EParserToken;
    DocPos: TDocPos;
  end;

  // Reads tokens from a stack of sources script + includes/macros
  TLapeTokenizer = class(TLapeBaseDeclClass)
  protected
    FSources: array of TLapeTokenizerSource;

    // The top source's text, and where it is being read.
    // The document's first char. Its FLen chars are followed by a #0
    FChars: PlpChar;
    FLen: Integer;
    FPos: Integer;
    FTokStart: Integer;
    FTok: EParserToken;
    FDocPos: TDocPos;

    FLastTok: EParserToken;
    FConditionals: TLapeConditionalStack;
    FOnHandleDirective: TLapeHandleDirective;

    function Identify: EParserToken; virtual;
    function HandleDirective: Boolean; virtual;
    function ReadToken: EParserToken; virtual;

    function setTok(ATok: EParserToken): EParserToken; virtual;
    function getCount: Integer; virtual;
    function getFileNames(Index: Integer): lpString; virtual;
    function getFileName: lpString; virtual;
    function getTokString: lpString; virtual;
    function getTokUInt64: UInt64; virtual;
    function getTokFloat: lpFloat; virtual;
    function getTokChar: lpChar; virtual;
    function getTokLen: Integer; virtual;
    function getDocPos: TDocPos; override;
  public
    constructor Create(OnHandleDirective: TLapeHandleDirective); reintroduce; virtual;
    destructor Destroy; override;

    procedure Reset; virtual;
    function InIgnore: Boolean; virtual;
    procedure PushConditional(Eval: Boolean); virtual;
    procedure PopConditional; virtual;
    procedure SwitchConditional; virtual;
    procedure CheckConditionalsClosed; virtual;
    procedure Push(const ADoc: lpString; const AFileName: lpString = ''); virtual;
    procedure PushFile(const AFileName: lpString; Encoding: TEncoding = nil); virtual;
    procedure PushMacro(const AValue: lpString); virtual;
    procedure Pop; virtual;

    function Next: EParserToken; virtual;
    function Expect(Token: EParserToken; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken; overload; virtual;
    function Expect(Tokens: EParserTokenSet; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken; overload; virtual;

    property Count: Integer read getCount;
    property FileNames[Index: Integer]: lpString read getFileNames;
    property FileName: lpString read getFileName;
    property Tok: EParserToken read FTok;
    property LastTok: EParserToken read FLastTok;
    property TokString: lpString read getTokString;
    property TokUInt64: UInt64 read getTokUInt64;
    property TokFloat: lpFloat read getTokFloat;
    property TokChar: lpChar read getTokChar;
    property TokLen: Integer read getTokLen;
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
  ParserToken_Keywords = [tk_kw_At..tk_kw_With, tk_op_AND, tk_op_DIV, tk_op_IN, tk_op_IS, tk_op_MOD, tk_op_NOT, tk_op_OR, tk_op_SHL, tk_op_SHR, tk_op_XOR];
  ParserToken_Symbols = [tk_sym_BracketClose..tk_sym_SemiColon];
  ParserToken_Types = [tk_typ_Float..tk_typ_Char];
  ParserToken_Hints = [tk_kw_Deprecated, tk_kw_Experimental, tk_kw_UnImplemented];

  Lape_Keywords: array[0..{$IFDEF Lape_PascalLabels}56{$ELSE}55{$ENDIF}] of TLapeKeyword = (
    (Keyword: 'AND'; Token: tk_op_AND),
    (Keyword: 'ARRAY'; Token: tk_kw_Array),
    (Keyword: 'AT'; Token: tk_kw_At),
    (Keyword: 'BEGIN'; Token: tk_kw_Begin),
    (Keyword: 'CASE'; Token: tk_kw_Case),
    (Keyword: 'CONST'; Token: tk_kw_Const),
    (Keyword: 'CONSTREF'; Token: tk_kw_ConstRef),
    (Keyword: 'DEPRECATED'; Token: tk_kw_Deprecated),
    (Keyword: 'DIV'; Token: tk_op_DIV),
    (Keyword: 'DO'; Token: tk_kw_Do),
    (Keyword: 'DOWNTO'; Token: tk_kw_DownTo),
    (Keyword: 'ELSE'; Token: tk_kw_Else),
    (Keyword: 'END'; Token: tk_kw_End),
    (Keyword: 'ENUM'; Token: tk_kw_Enum),
    (Keyword: 'EXCEPT'; Token: tk_kw_Except),
    (Keyword: 'EXPERIMENTAL'; Token: tk_kw_Experimental),
    (Keyword: 'EXTERNAL'; Token: tk_kw_External),
    (Keyword: 'FINALLY'; Token: tk_kw_Finally),
    (Keyword: 'FOR'; Token: tk_kw_For),
    (Keyword: 'FORWARD'; Token: tk_kw_Forward),
    (Keyword: 'FUNCTION'; Token: tk_kw_Function),
    (Keyword: 'IF'; Token: tk_kw_If),
    (Keyword: 'IN'; Token: tk_op_IN),
    (Keyword: 'IS'; Token: tk_op_IS),
    {$IFDEF Lape_PascalLabels}
    (Keyword: 'LABEL'; Token: tk_kw_Label),
    {$ENDIF}
    (Keyword: 'MOD'; Token: tk_op_MOD),
    (Keyword: 'NOT'; Token: tk_op_NOT),
    (Keyword: 'OBJECT'; Token: tk_kw_Object),
    (Keyword: 'OF'; Token: tk_kw_Of),
    (Keyword: 'OPERATOR'; Token: tk_kw_Operator),
    (Keyword: 'OR'; Token: tk_op_OR),
    (Keyword: 'OUT'; Token: tk_kw_Out),
    (Keyword: 'OVERLOAD'; Token: tk_kw_Overload),
    (Keyword: 'OVERRIDE'; Token: tk_kw_Override),
    (Keyword: 'PACKED'; Token: tk_kw_Packed),
    (Keyword: 'PRIVATE'; Token: tk_kw_Private),
    (Keyword: 'PROCEDURE'; Token: tk_kw_Procedure),
    (Keyword: 'PROGRAM'; Token: tk_kw_Program),
    (Keyword: 'PROPERTY'; Token: tk_kw_Property),
    (Keyword: 'RECORD'; Token: tk_kw_Record),
    (Keyword: 'REPEAT'; Token: tk_kw_Repeat),
    (Keyword: 'SET'; Token: tk_kw_Set),
    (Keyword: 'SHL'; Token: tk_op_SHL),
    (Keyword: 'SHR'; Token: tk_op_SHR),
    (Keyword: 'STATIC'; Token: tk_kw_Static),
    (Keyword: 'STRICT'; Token: tk_kw_Strict),
    (Keyword: 'THEN'; Token: tk_kw_Then),
    (Keyword: 'TO'; Token: tk_kw_To),
    (Keyword: 'TRY'; Token: tk_kw_Try),
    (Keyword: 'TYPE'; Token: tk_kw_Type),
    (Keyword: 'UNIMPLEMENTED'; Token: tk_kw_UnImplemented),
    (Keyword: 'UNION'; Token: tk_kw_Union),
    (Keyword: 'UNTIL'; Token: tk_kw_Until),
    (Keyword: 'VAR'; Token: tk_kw_Var),
    (Keyword: 'WHILE'; Token: tk_kw_While),
    (Keyword: 'WITH'; Token: tk_kw_With),
    (Keyword: 'XOR'; Token: tk_op_XOR)
  );

var
  Lape_KeywordLookup: array['A'..'Z'] of array of TLapeKeyword;

const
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

function LapeTokenToString(Token: EParserToken): lpString;
function ParserTokenToOperator(Token: EParserToken): EOperator;
function FloatToStrDot(Value: Extended): string;
function StrToFloatDot(const Str: string): Extended;
function StrToFloatDotDef(const Str: string; Default: Extended): Extended;

// The smallest whole number type that Str fits in
function DetermineIntType(const Str: lpString): ELapeBaseType; overload;
// The smallest integer type that holds Value.
function DetermineIntType(Value: Int64): ELapeBaseType; overload;
// The whole number type of Size bytes.
function DetermineIntType(Size: Integer; Signed: Boolean): ELapeBaseType; overload;

var
  LapeFormatSettings: TFormatSettings;

implementation

uses
  typinfo, Math,
  lpmessages;

{$IFDEF Delphi}
  {$WARN WIDECHAR_REDUCED OFF}
{$ENDIF}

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

function TLapeTokenizer.Identify: EParserToken;
var
  CommentLevel: Integer;

  function Alpha: EParserToken; {$IFDEF FPC}inline;{$ENDIF}
  var
    Start: Integer;
    Letter: AnsiChar;
    i, j, Len: Integer;
  begin
    Start := FPos;
    while (FChars[FPos + 1] in ['0'..'9', 'A'..'Z', '_', 'a'..'z']) do
      Inc(FPos);

    Len := (FPos - Start) + 1;
    Letter := AnsiChar(UpCase(FChars[Start]));
    if (Letter in ['A'..'Z']) then
      for i := 0 to High(Lape_KeywordLookup[Letter]) do
        with Lape_KeywordLookup[Letter][i] do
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
        // Past the (*, so (*) does not close itself.
        CommentLevel := 1;
        Inc(FPos, 2);

        while (FChars[FPos] <> #0) do
        begin
          if (FChars[FPos] = '(') and (FChars[FPos + 1] = '*') then
          begin
            Inc(CommentLevel);
            Inc(FPos);
          end
          else if (FChars[FPos] = '*') and (FChars[FPos + 1] = ')') then
          begin
            Dec(CommentLevel);
            Inc(FPos);
            if (CommentLevel = 0) then
              Break;
          end;

          Inc(FPos);
        end;

        if (FChars[FPos] = #0) then
          LapeExceptionFmt(lpeUnClosedComment, [], [Self]);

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

function TLapeTokenizer.HandleDirective: Boolean;
var
  Directive, Argument: lpString;
  Start: Integer;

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
      end;
    end;
  end;

begin
  if ({$IFNDEF FPC}@{$ENDIF}FOnHandleDirective <> nil) then
  begin
    // The name: letters, digits and _ straight after the $.
    if (not (FChars[FPos + 1] in ['A'..'Z', 'a'..'z', '_'])) then
      LapeExceptionFmt(lpeExpected, ['Directive name'], DocPos);

    Start := FPos + 1;
    while (FChars[FPos + 1] in ['A'..'Z', 'a'..'z', '0'..'9', '_']) do
      Inc(FPos);
    SetString(Directive, FChars + Start, FPos - Start + 1);

    while (FChars[FPos + 1] in [#9, #10, #13, #32]) do
      Inc(FPos);
  end;

  Start := FPos + 1;
  SkipArgument();
  SetString(Argument, FChars + Start, FPos - Start + 1);
  Inc(FPos);

  // Checked before calling the handler, which can push a source and so load other fields.
  if (FChars[FPos] <> '}') then
    LapeExceptionFmt(lpeExpectedOther, ['EOF', '}'], DocPos);

  if ({$IFNDEF FPC}@{$ENDIF}FOnHandleDirective <> nil) then
    Result := FOnHandleDirective(Self, Directive, Argument)
  else
    Result := False;
end;

function TLapeTokenizer.setTok(ATok: EParserToken): EParserToken;
begin
  FTok := ATok;
  Result := ATok;
end;

function TLapeTokenizer.getTokUInt64: UInt64;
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

function TLapeTokenizer.getTokFloat: lpFloat;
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

function TLapeTokenizer.getTokChar: lpChar;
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

function TLapeTokenizer.getTokLen: Integer;
begin
  Result := FPos - FTokStart + 1;
end;

function TLapeTokenizer.getTokString: lpString;
begin
  if (FPos < 0) or (FPos >= FLen) then
    Result := ''
  else
    SetString(Result, FChars + FTokStart, FPos - FTokStart + 1);
end;

function TLapeTokenizer.getCount: Integer;
begin
  Result := Length(FSources);
end;

function TLapeTokenizer.getFileNames(Index: Integer): lpString;
begin
  Result := FSources[Index].FileName;
end;

function TLapeTokenizer.getFileName: lpString;
begin
  if (Length(FSources) > 0) then
    Result := FSources[High(FSources)].FileName
  else
    Result := '';
end;

function TLapeTokenizer.getDocPos: TDocPos;
var
  i, TokStart: Integer;
  At: TDocPos;
begin
  if (Length(FSources) = 0) then
    Exit(NullDocPos);

  i := High(FSources);
  while (i > 0) and FSources[i].IsMacro do
    Dec(i);

  if (i = High(FSources)) then
  begin
    At := FDocPos;
    TokStart := FTokStart;
  end else
  begin
    At := FSources[i].DocPos;
    TokStart := FSources[i].TokStart;
  end;

  Result.Line := At.Line + 1;
  if (Integer(At.Col) > TokStart) then
    Result.Col := 0
  else
    Result.Col := 1 + UInt32(TokStart) - At.Col;
  Result.FileName := FSources[i].FileName;
end;

function TLapeTokenizer.ReadToken: EParserToken;
var
  i: Integer;
begin
  case FTok of
    tk_NewLine:
      begin
        Inc(FDocPos.Line);
        FDocPos.Col := FPos + 1;
      end;
    tk_Comment, tk_typ_HereString, tk_Directive:
      for i := FTokStart to FPos do
        if (FChars[i] = #10) or ((FChars[i] = #13) and (FChars[i + 1] <> #10)) then
        begin
          Inc(FDocPos.Line);
          FDocPos.Col := i + 1;
        end;
  end;

  Inc(FPos);
  if (FPos < 0) or (FPos >= FLen) then
    Result := setTok(tk_NULL)
  else
    Result := Identify();
end;

constructor TLapeTokenizer.Create(OnHandleDirective: TLapeHandleDirective);
begin
  inherited Create();

  FOnHandleDirective := OnHandleDirective;
  FConditionals := TLapeConditionalStack.Create(0);

  Reset();
end;

destructor TLapeTokenizer.Destroy;
begin
  FConditionals.Free();

  inherited;
end;

procedure TLapeTokenizer.Reset;
begin
  while (Length(FSources) > 1) do
    Pop();

  FPos := -1;
  FTokStart := 0;
  FTok := tk_NULL;
  FDocPos := NullDocPos;
  FConditionals.Reset();
  FLastTok := tk_NULL;
end;

function TLapeTokenizer.InIgnore: Boolean;
begin
  Result := (FConditionals.Cur >= 0) and (not FConditionals.Top.Eval);
end;

procedure TLapeTokenizer.PushConditional(Eval: Boolean);
var
  Conditional: TLapeConditional;
begin
  Conditional.Eval := Eval;
  Conditional.Pos := DocPos;
  FConditionals.Push(Conditional);
end;

procedure TLapeTokenizer.PopConditional;
begin
  if (FConditionals.Cur < 0) then
    LapeException(lpeLostConditional, DocPos);
  FConditionals.Pop();
end;

procedure TLapeTokenizer.SwitchConditional;
var
  Conditional: TLapeConditional;
begin
  if (FConditionals.Cur < 0) then
    LapeException(lpeLostConditional, DocPos);

  Conditional := FConditionals.Pop();
  Conditional.Eval := (not InIgnore()) and (not Conditional.Eval);
  FConditionals.Push(Conditional);
end;

procedure TLapeTokenizer.CheckConditionalsClosed;
begin
  if (FConditionals.Cur >= 0) then
    LapeException(lpeConditionalNotClosed, FConditionals.Top.Pos);
end;

procedure TLapeTokenizer.Push(const ADoc: lpString; const AFileName: lpString = '');
begin
  if (Length(FSources) >= 256) then
    LapeException(lpeTooDeeplyNested, DocPos);

  if (Length(FSources) > 0) then
    with FSources[High(FSources)] do
    begin
      Pos := FPos;
      TokStart := FTokStart;
      Tok := FTok;
      DocPos := FDocPos;
    end;

  SetLength(FSources, Length(FSources) + 1);
  FSources[High(FSources)].Doc := ADoc;
  FSources[High(FSources)].FileName := AFileName;
  FSources[High(FSources)].IsMacro := False;

  FChars := PlpChar(ADoc);
  FLen := Length(ADoc);
  FPos := -1;
  FTokStart := 0;
  FTok := tk_NULL;
  FDocPos := NullDocPos;
end;

procedure TLapeTokenizer.PushFile(const AFileName: lpString; Encoding: TEncoding = nil);
var
  StrList: TStringList;
begin
  if (Encoding = nil) then
    Encoding := TEncoding.ANSI;

  StrList := TStringList.Create();
  try
    StrList.LoadFromFile(string(AFileName), Encoding);
    Push(lpString(StrList.Text), AFileName);
  finally
    StrList.Free();
  end;
end;

procedure TLapeTokenizer.PushMacro(const AValue: lpString);
begin
  Push(AValue);
  FSources[High(FSources)].IsMacro := True;
end;

procedure TLapeTokenizer.Pop;
begin
  SetLength(FSources, High(FSources));

  if (Length(FSources) > 0) then
    with FSources[High(FSources)] do
    begin
      FChars := PlpChar(Doc);
      FLen := Length(Doc);
      FPos := Pos;
      FTokStart := TokStart;
      FTok := Tok;
      FDocPos := DocPos;
    end
  else
  begin
    FChars := nil;
    FLen := 0;
    FPos := -1;
    FTokStart := 0;
    FTok := tk_NULL;
    FDocPos := NullDocPos;
  end;
end;

function TLapeTokenizer.Next: EParserToken;
begin
  FLastTok := FTok;
  if (Length(FSources) = 0) then
    Exit(tk_NULL);

  repeat
    Result := ReadToken();
    while (Result = tk_NULL) and (Length(FSources) > 1) do
    begin
      Pop();
      Result := ReadToken();
    end;
  until (Result = tk_NULL) or ((not (Result in TokJunk)) and (not InIgnore()));
end;

function TLapeTokenizer.Expect(Token: EParserToken; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken;
begin
  if NextBefore then
    Next();
  Result := FTok;
  if (Result <> Token) then
    LapeExceptionFmt(lpeExpectedOther, [TokString, LapeTokenToString(Token)], DocPos);
  if NextAfter then
    Next();
end;

function TLapeTokenizer.Expect(Tokens: EParserTokenSet; NextBefore: Boolean = True; NextAfter: Boolean = False): EParserToken;
begin
  if NextBefore then
    Next();
  Result := FTok;
  if (not (Result in Tokens)) then
    LapeExceptionFmt(lpeUnexpectedToken, [LapeTokenToString(Result)], DocPos);
  if NextAfter then
    Next();
end;

procedure LapeBuildKeywordLookup;
var
  i: Integer;
  Letter: AnsiChar;
begin
  for i := 0 to High(Lape_Keywords) do
  begin
    Letter := AnsiChar(Lape_Keywords[i].Keyword[1]);
    SetLength(Lape_KeywordLookup[Letter], Length(Lape_KeywordLookup[Letter]) + 1);
    Lape_KeywordLookup[Letter][High(Lape_KeywordLookup[Letter])] := Lape_Keywords[i];
  end;
end;

initialization
  LapeFormatSettings := FormatSettings;
  LapeFormatSettings.DecimalSeparator := '.';

  LapeBuildKeywordLookup();

end.


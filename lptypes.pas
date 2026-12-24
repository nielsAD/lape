{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  General basetypes and objects.
}
unit lptypes;

{$I lape.inc}

interface

uses
  Classes, SysUtils;

type
  PUInt8 = ^UInt8;
  PInt8 = ^Int8;
  PUInt16 = ^UInt16;
  PInt16 = ^Int16;
  PUInt32 = ^UInt32;
  PInt32 = ^Int32;
  PUInt64 = ^UInt64;
  PInt64 = ^Int64;

  PByteBool = ^ByteBool;

  {$IFNDEF FPC}
  PtrInt = NativeInt;
  PtrUInt = NativeUInt;
  PPtrInt = ^PtrInt;
  PPtrUInt = ^PtrUInt;

  SizeInt = {$IFDEF CPUX64}Int64{$ELSE}Int32{$ENDIF};
  SizeUInt = {$IFDEF CPUX64}UInt64{$ELSE}UInt32{$ENDIF};
  PSizeInt = ^SizeInt;
  PSizeUInt = ^SizeUInt;
  {$ENDIF}

  {$IFDEF Lape_Unicode}
  lpString = UnicodeString;
  lpChar = WideChar;
  {$ELSE}
  lpString = AnsiString;
  lpChar = AnsiChar;
  {$ENDIF}
  PlpString = ^lpString;

  PlpChar = {$IFDEF Lape_Unicode}PWideChar{$ELSE}PAnsiChar{$ENDIF};

  {$IFDEF Lape_NoExtended}
  lpFloat = Double;
  {$ELSE}
  lpFloat = Extended;
  {$ENDIF}
  PlpFloat = ^lpFloat;

  TVarRecArray = array of TVarRec;
  TVarRecContainer = record
    CVar: Variant;
    case SizeInt of
      vtExtended: (CExtended: Extended);
      vtString  : (CShortString: shortstring);
      vtCurrency: (CCurrency: Currency);
      vtInt64   : (CInt64: Int64);
      {$IFDEF FPC}
      vtQWord   : (CQWord: QWord);
      {$ENDIF}
  end;
  TVarRecContainerArray = array of TVarRecContainer;

  TVarRecList = record
    Containers: TVarRecContainerArray;
    VarRecs: TVarRecArray;
  end;

  PStringArray = ^TStringArray;
  TStringArray = array of lpString;
  TByteArray = array of Byte;
  TIntegerArray = array of Integer;
  TInt64Array = array of Int64;
  TSingleArray = array of Single;
  TDoubleArray = array of Double;
  TExtendedArray = array of Extended;
  TInitBool = (bUnknown, bFalse, bTrue);

  TCodeArray = TByteArray;
  PCodeArray = ^TCodeArray;

  PParamArray = ^TParamArray;
  TParamArray = array[Word] of Pointer;

  PDocPos = ^TDocPos;
  TDocPos = record
    Line, Col: UInt32;
    FileName: lpString;

    class function Create(ALine, ACol: UInt32; const AFileName: lpString): TDocPos; static;
    class function CreateInternal(const AName: lpString): TDocPos; static;

    function isEmpty: Boolean; inline;
    function isInternal: Boolean; inline;
  end;

  TLapeRange = record
    Lo, Hi: Int64;
  end;

  TCodePos = SizeUInt;
  PCodePos = ^TCodePos;

  TCodeOffset = SizeInt;
  PCodeOffset = ^TCodeOffset;

  TStackOffset = NativeUInt;
  TFrameOffset = NativeUInt;
  TPointerOffset = NativeInt;
  TParamSize = NativeUInt;

  PStackOffset = ^TStackOffset;
  PFrameOffset = ^TFrameOffset;
  PPointerOffset = ^TPointerOffset;
  PParamSize = ^TParamSize;

  // Where a value lives, named like the instruction operands (Ptr, Var, PVar):
  //   mpNone:   no location (NullResVar), e.g. no right operand
  //   mpGlobal: a fixed address, GlobalVar.Ptr                                 (Ptr operand)
  //   mpVar:    in the current frame, at Frame + LocalVar.Offset + Offset      (Var operand)
  //   mpPVar:   behind a pointer held in the frame, at PPointer(Frame + LocalVar.Offset)^ + Offset
  //             e.g. arr[i], p^, s[i] and var parameters                       (PVar operand)
  EMemoryPos = (mpNone, mpGlobal, mpVar, mpPVar);
  TLapeEvalProc = procedure(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
  TLapeImportedProc = procedure(const Params: PParamArray); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
  TLapeImportedFunc = procedure(const Params: PParamArray; const Result: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}

  ELoopType = (loopUp, loopDown, loopOver);
  ELoopOverWhat = (loopOverArray, loopOverEnum, loopOverSet);
  EPropertyType = (ptRead, ptWrite);
  EMethodDef = (mdUnspecified, mdOperator, mdProperty);

  ELapeBaseType = (
    ltUnknown,
    ltUInt8, ltInt8, ltUInt16, ltInt16, ltUInt32, ltInt32, ltUInt64, ltInt64,    //Integer
    ltCurrency, ltSingle, ltDouble, {$IFNDEF Lape_NoExtended}ltExtended,{$ENDIF} //Real
    ltBoolean, ltByteBool, ltWordBool, ltLongBool,                               //Boolean
    ltAnsiChar, ltWideChar,                                                      //Char
    ltShortString, ltAnsiString, ltWideString, ltUnicodeString,                  //String
    ltVariant,                                                                   //Variant
    ltSmallEnum, ltLargeEnum, ltSmallSet, ltLargeSet,                            //Set
    ltPointer,                                                                   //Pointer
    ltRecord, ltUnion,                                                           //Struct
    ltDynArray, ltStaticArray,                                                   //Array
    ltScriptMethod, ltImportedMethod                                             //Methods
  );

  LapeIntegerTypeRange = ltUInt8..ltInt64;

  EOperatorAssociative = (assocNone, assocLeft, assocRight);
  EOperator = (
    op_Unknown,

    //Same order as lptokenizer.EParserToken
    op_cmp_Equal,
    op_cmp_GreaterThan,
    op_cmp_GreaterThanOrEqual,
    op_cmp_LessThan,
    op_cmp_LessThanOrEqual,
    op_cmp_NotEqual,

    op_Addr,
    op_AND,
    op_Assign,
    op_AssignDiv,
    op_AssignMinus,
    op_AssignMul,
    op_AssignPlus,
    op_Deref,
    op_DIV,
    op_Divide,
    op_Dot,
    op_IN,
    op_IS,
    op_Index,
    op_Minus,
    op_MOD,
    op_Multiply,
    op_NOT,
    op_OR,
    op_Plus,
    op_Power,
    op_SHL,
    op_SHR,
    op_XOR,

    //Extra
    op_UnaryMinus,
    op_UnaryPlus
  );

  ELapeSmallEnum = (__LapeSmallEnum1,__LapeSmallEnum2,__LapeSmallEnum3,__LapeSmallEnum4,__LapeSmallEnum5,__LapeSmallEnum6,__LapeSmallEnum7,__LapeSmallEnum8,__LapeSmallEnum9,__LapeSmallEnum10,__LapeSmallEnum11,__LapeSmallEnum12,__LapeSmallEnum13,__LapeSmallEnum14,__LapeSmallEnum15,__LapeSmallEnum16,__LapeSmallEnum17,__LapeSmallEnum18,__LapeSmallEnum19,__LapeSmallEnum20,__LapeSmallEnum21,__LapeSmallEnum22,__LapeSmallEnum23,__LapeSmallEnum24,__LapeSmallEnum25,__LapeSmallEnum26,__LapeSmallEnum27,__LapeSmallEnum28,__LapeSmallEnum29,__LapeSmallEnum30,__LapeSmallEnum31,__LapeSmallEnum32);
  ELapeLargeEnum = (__LapeLargeEnum1,__LapeLargeEnum2,__LapeLargeEnum3,__LapeLargeEnum4,__LapeLargeEnum5,__LapeLargeEnum6,__LapeLargeEnum7,__LapeLargeEnum8,__LapeLargeEnum9,__LapeLargeEnum10,__LapeLargeEnum11,__LapeLargeEnum12,__LapeLargeEnum13,__LapeLargeEnum14,__LapeLargeEnum15,__LapeLargeEnum16,__LapeLargeEnum17,__LapeLargeEnum18,__LapeLargeEnum19,__LapeLargeEnum20,__LapeLargeEnum21,__LapeLargeEnum22,__LapeLargeEnum23,__LapeLargeEnum24,__LapeLargeEnum25,__LapeLargeEnum26,__LapeLargeEnum27,__LapeLargeEnum28,__LapeLargeEnum29,__LapeLargeEnum30,__LapeLargeEnum31,__LapeLargeEnum32,__LapeLargeEnum33,__LapeLargeEnum34,__LapeLargeEnum35,__LapeLargeEnum36,__LapeLargeEnum37,__LapeLargeEnum38,__LapeLargeEnum39,__LapeLargeEnum40,__LapeLargeEnum41,__LapeLargeEnum42,__LapeLargeEnum43,__LapeLargeEnum44,__LapeLargeEnum45,__LapeLargeEnum46,__LapeLargeEnum47,__LapeLargeEnum48,__LapeLargeEnum49,__LapeLargeEnum50,
                    __LapeLargeEnum51,__LapeLargeEnum52,__LapeLargeEnum53,__LapeLargeEnum54,__LapeLargeEnum55,__LapeLargeEnum56,__LapeLargeEnum57,__LapeLargeEnum58,__LapeLargeEnum59,__LapeLargeEnum60,__LapeLargeEnum61,__LapeLargeEnum62,__LapeLargeEnum63,__LapeLargeEnum64,__LapeLargeEnum65,__LapeLargeEnum66,__LapeLargeEnum67,__LapeLargeEnum68,__LapeLargeEnum69,__LapeLargeEnum70,__LapeLargeEnum71,__LapeLargeEnum72,__LapeLargeEnum73,__LapeLargeEnum74,__LapeLargeEnum75,__LapeLargeEnum76,__LapeLargeEnum77,__LapeLargeEnum78,__LapeLargeEnum79,__LapeLargeEnum80,__LapeLargeEnum81,__LapeLargeEnum82,__LapeLargeEnum83,__LapeLargeEnum84,__LapeLargeEnum85,__LapeLargeEnum86,__LapeLargeEnum87,__LapeLargeEnum88,__LapeLargeEnum89,__LapeLargeEnum90,__LapeLargeEnum91,__LapeLargeEnum92,__LapeLargeEnum93,__LapeLargeEnum94,__LapeLargeEnum95,__LapeLargeEnum96,__LapeLargeEnum97,__LapeLargeEnum98,__LapeLargeEnum99,__LapeLargeEnum100,
                    __LapeLargeEnum101,__LapeLargeEnum102,__LapeLargeEnum103,__LapeLargeEnum104,__LapeLargeEnum105,__LapeLargeEnum106,__LapeLargeEnum107,__LapeLargeEnum108,__LapeLargeEnum109,__LapeLargeEnum110,__LapeLargeEnum111,__LapeLargeEnum112,__LapeLargeEnum113,__LapeLargeEnum114,__LapeLargeEnum115,__LapeLargeEnum116,__LapeLargeEnum117,__LapeLargeEnum118,__LapeLargeEnum119,__LapeLargeEnum120,__LapeLargeEnum121,__LapeLargeEnum122,__LapeLargeEnum123,__LapeLargeEnum124,__LapeLargeEnum125,__LapeLargeEnum126,__LapeLargeEnum127,__LapeLargeEnum128,__LapeLargeEnum129,__LapeLargeEnum130,__LapeLargeEnum131,__LapeLargeEnum132,__LapeLargeEnum133,__LapeLargeEnum134,__LapeLargeEnum135,__LapeLargeEnum136,__LapeLargeEnum137,__LapeLargeEnum138,__LapeLargeEnum139,__LapeLargeEnum140,__LapeLargeEnum141,__LapeLargeEnum142,__LapeLargeEnum143,__LapeLargeEnum144,__LapeLargeEnum145,__LapeLargeEnum146,__LapeLargeEnum147,__LapeLargeEnum148,__LapeLargeEnum149,__LapeLargeEnum150,
                    __LapeLargeEnum151,__LapeLargeEnum152,__LapeLargeEnum153,__LapeLargeEnum154,__LapeLargeEnum155,__LapeLargeEnum156,__LapeLargeEnum157,__LapeLargeEnum158,__LapeLargeEnum159,__LapeLargeEnum160,__LapeLargeEnum161,__LapeLargeEnum162,__LapeLargeEnum163,__LapeLargeEnum164,__LapeLargeEnum165,__LapeLargeEnum166,__LapeLargeEnum167,__LapeLargeEnum168,__LapeLargeEnum169,__LapeLargeEnum170,__LapeLargeEnum171,__LapeLargeEnum172,__LapeLargeEnum173,__LapeLargeEnum174,__LapeLargeEnum175,__LapeLargeEnum176,__LapeLargeEnum177,__LapeLargeEnum178,__LapeLargeEnum179,__LapeLargeEnum180,__LapeLargeEnum181,__LapeLargeEnum182,__LapeLargeEnum183,__LapeLargeEnum184,__LapeLargeEnum185,__LapeLargeEnum186,__LapeLargeEnum187,__LapeLargeEnum188,__LapeLargeEnum189,__LapeLargeEnum190,__LapeLargeEnum191,__LapeLargeEnum192,__LapeLargeEnum193,__LapeLargeEnum194,__LapeLargeEnum195,__LapeLargeEnum196,__LapeLargeEnum197,__LapeLargeEnum198,__LapeLargeEnum199,__LapeLargeEnum200,
                    __LapeLargeEnum201,__LapeLargeEnum202,__LapeLargeEnum203,__LapeLargeEnum204,__LapeLargeEnum205,__LapeLargeEnum206,__LapeLargeEnum207,__LapeLargeEnum208,__LapeLargeEnum209,__LapeLargeEnum210,__LapeLargeEnum211,__LapeLargeEnum212,__LapeLargeEnum213,__LapeLargeEnum214,__LapeLargeEnum215,__LapeLargeEnum216,__LapeLargeEnum217,__LapeLargeEnum218,__LapeLargeEnum219,__LapeLargeEnum220,__LapeLargeEnum221,__LapeLargeEnum222,__LapeLargeEnum223,__LapeLargeEnum224,__LapeLargeEnum225,__LapeLargeEnum226,__LapeLargeEnum227,__LapeLargeEnum228,__LapeLargeEnum229,__LapeLargeEnum230,__LapeLargeEnum231,__LapeLargeEnum232,__LapeLargeEnum233,__LapeLargeEnum234,__LapeLargeEnum235,__LapeLargeEnum236,__LapeLargeEnum237,__LapeLargeEnum238,__LapeLargeEnum239,__LapeLargeEnum240,__LapeLargeEnum241,__LapeLargeEnum242,__LapeLargeEnum243,__LapeLargeEnum244,__LapeLargeEnum245,__LapeLargeEnum246,__LapeLargeEnum247,__LapeLargeEnum248,__LapeLargeEnum249,__LapeLargeEnum250,
                    __LapeLargeEnum251,__LapeLargeEnum252,__LapeLargeEnum253,__LapeLargeEnum254,__LapeLargeEnum255,__LapeLargeEnum256);
  TLapeSmallSet = set of ELapeSmallEnum;
  TLapeLargeSet = set of ELapeLargeEnum;

  PLapeSmallEnum = ^ELapeSmallEnum;
  PLapeLargeEnum = ^ELapeLargeEnum;
  PLapeSmallSet = ^TLapeSmallSet;
  PLapeLargeSet = ^TLapeLargeSet;

  {$IF DEFINED(FPC) AND (NOT DEFINED(MSWINDOWS))}
    {$DEFINE Interface_CDecl}
  {$IFEND}

  TLapeBaseClass = class(TObject, IUnknown)
  protected
    function _AddRef: Integer; {$IFDEF Interface_CDecl}cdecl{$ELSE}stdcall{$ENDIF};
    function _Release: Integer; {$IFDEF Interface_CDecl}cdecl{$ELSE}stdcall{$ENDIF};
  public
    constructor Create; virtual;
    function QueryInterface({$IFDEF FPC}constref{$ELSE}const{$ENDIF} IID: TGUID; out Obj): HResult; {$IFDEF Interface_CDecl}cdecl{$ELSE}stdcall{$ENDIF};
    function GetSelf: TLapeBaseClass; inline;
  end;

  TLapeBaseDeclClass = class(TLapeBaseClass)
  protected
    function getDocPos: TDocPos; virtual; abstract;
  public
    property DocPos: TDocPos read getDocPos;
  end;

  {$IFDEF FPC}generic{$ENDIF} TLapeList<_T> = class(TLapeBaseClass)
  public type
    TTArray = {$IFDEF Delphi}TArray<_T>{$ELSE}array of _T{$ENDIF};
  protected
    FDuplicates: TDuplicates;
    FItems: TTArray;
    FCount: Integer;

    function getItem(Index: Integer): _T; virtual;
    procedure setItem(Index: Integer; Item: _T); virtual;
  public
    InvalidVal: _T;

    constructor Create(InvalidValue: _T; ADuplicates: TDuplicates); reintroduce; virtual;
    procedure Clear; virtual;

    function Add(Item: _T): Integer; virtual;
    function Insert(Item: _T; Index: Integer): Integer; virtual;

    function Delete(Index: Integer): _T; virtual;
    function DeleteItem(Item: _T): _T; virtual;

    procedure MoveItem(AFrom, ATo: Integer); virtual;
    procedure SwapItem(AFrom, ATo: Integer); virtual;

    function IndicesOf(Item: _T): TIntegerArray; virtual;
    function IndexOf(Item: _T; Lo, Hi: Integer): Integer; overload; virtual;
    function IndexOf(Item: _T): Integer; overload; virtual;
    function ExistsItem(Item: _T): Boolean;

    procedure ImportFromArray(Arr: TTArray); virtual;
    function ExportToArray: TTArray; virtual;

    property Items[Index: Integer]: _T read getItem write setItem; default;
    property Count: Integer read FCount;
    property Duplicates: TDuplicates read FDuplicates write FDuplicates;
  end;

  // Keys are not case sensitive
  {$IFDEF FPC}generic{$ENDIF} TLapeDictionary<_T> = class(TLapeBaseClass)
  protected type
    TItem = record
      Key: lpString;
      Hash: UInt32;
      Value: _T;
    end;
  protected
    FItems: array of TItem;
    FCount: Integer;
    FInvalidVal: _T;

    function getItem(AKey: lpString): _T;
    procedure setItem(AKey: lpString; Value: _T);
    function getItemI(Index: Integer): _T;
    function getKey(Index: Integer): lpString;
  public
    constructor Create(InvalidVal: _T); reintroduce; virtual;

    procedure Add(AKey: lpString; Value: _T); // Allows duplicates
    function IndexOfKey(AKey: lpString): Integer;
    function ExistsKey(AKey: lpString): Boolean;

    property Items[AKey: lpString]: _T read getItem write setItem; default;
    property ItemsI[Index: Integer]: _T read getItemI;
    property Key[Index: Integer]: lpString read getKey;
    property Count: Integer read FCount;
  end;

  {$IFDEF FPC}generic{$ENDIF} TLapeSorter<_T> = class
  public type
    TWeightArr = array of _T;
  protected
    class procedure DoQuickSort(const Arr: PByte; const ElSize: SizeInt; var Weights: TWeightArr; iLo, iHi: SizeInt; const SortUp: Boolean);
  public
    class procedure QuickSort(const Arr: PByte; const ElSize, Len: SizeInt; var Weights: TWeightArr; const SortUp: Boolean);
  end;

  TLapeDeclaration = class;
  TLapeDeclarationClass = class of TLapeDeclaration;
  TLapeDeclArray = array of TLapeDeclaration;

  TLapeDeclarationList = class(TLapeBaseClass)
  protected
    FItems: TLapeDeclArray;
    FCount: Integer;

    // A hash index over FItems. A name's hash picks a bucket: FBuckets[Bucket] is the position in FItems of the first
    // declaration in it, and FNext[Position] the position of the next, -1 ending the chain.
    // Unnamed declarations are in no chain.
    FBuckets: array of Int32;
    FNext: array of Int32;
    // The index is out of date
    FNeedRebuild: Boolean;

    procedure AddToChain(Index: Integer);
    procedure Rebuild;
    function Find(const Name: lpString; AClass: TLapeDeclarationClass): TLapeDeclaration;
    procedure NameChanged(Decl: TLapeDeclaration; OldHash: UInt32);

    function getItem(Index: Integer): TLapeDeclaration;
  public
    Parent: TLapeDeclarationList;

    constructor Create; reintroduce; virtual;
    destructor Destroy; override;

    procedure Clear; virtual;
    procedure ClearByClass(AClass: TLapeDeclarationClass); virtual;
    procedure ClearSubDeclarations; virtual;

    procedure Add(Decl: TLapeDeclaration); virtual;
    function Contains(Decl: TLapeDeclaration; CheckParent: TInitBool): Boolean; virtual;
    function IndexOf(Decl: TLapeDeclaration): Integer; virtual;
    function Extract(Decl: TLapeDeclaration): TLapeDeclaration; virtual;

    function Get(Name: lpString; out Decl: TLapeDeclaration; CheckParent: TInitBool; AClass: TLapeDeclarationClass = nil): Boolean; virtual;
    function GetByClass(AClass: TLapeDeclarationClass; CheckParent: TInitBool): TLapeDeclArray; virtual;

    property Count: Integer read FCount;
    property Items[Index: Integer]: TLapeDeclaration read getItem; default;
  end;

  EDeclarationUsed = (duFalse, duTrue, duIgnore);

  TLapeDeclarationHintCallback = procedure(Msg: lpString; Args: array of const; ADocPos: TDocPos) of object;

  ELapeDeclarationHint = (ldhDeprecated, ldhExperimental, ldhUnImplemented);
  ELapeDeclarationHints = set of ELapeDeclarationHint;
  TLapeDeclarationHints = record
    Types: ELapeDeclarationHints;
    Message: lpString;
  end;

  TLapeDeclaration = class(TLapeBaseDeclClass)
  protected
    FList: TLapeDeclarationList;

    FName: lpString;
    FNameHash: UInt32;

    FHints: TLapeDeclarationHints;
    FDocPos: TDocPos;

    function getDocPos: TDocPos; override;
    procedure setList(AList: TLapeDeclarationList); virtual;
    procedure setName(const AName: lpString); virtual;
  public
    Used: EDeclarationUsed;

    constructor Create(AName: lpString = ''; AList: TLapeDeclarationList = nil); reintroduce; virtual;
    destructor Destroy; override;

    procedure AddHint(Typ: ELapeDeclarationHint; Msg: lpString = ''); virtual;
    procedure CopyHints(From: TLapeDeclaration); virtual;
    procedure WriteHints(Callback: TLapeDeclarationHintCallback; ADocPos: TDocPos); virtual;
    function HasHints: Boolean; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function HasDocPos: Boolean; {$IFDEF Lape_Inline}inline;{$ENDIF}

    property DeclarationList: TLapeDeclarationList read FList write setList;
    property Name: lpString read FName write setName;
    property DocPos: TDocPos read FDocPos write FDocPos;
    property NameHash: UInt32 read FNameHash;
    property Hints: TLapeDeclarationHints read FHints;
  end;

  TLapeManagingDeclaration = class(TLapeDeclaration)
  protected
    FManagedDecls: TLapeDeclarationList;
  public
    FreeDecls: Boolean;

    constructor Create(AName: lpString = ''; AList: TLapeDeclarationList = nil); override;
    destructor Destroy; override;

    procedure setManagedDecls(ADecls: TLapeDeclarationList; DoManage: Boolean); overload; virtual;
    procedure setManagedDecls(ADecls: TLapeDeclarationList); overload; virtual;
    procedure inheritManagedDecls(ADecls: TLapeManagingDeclaration; AReplace: Boolean = False); virtual;

    procedure addSubDeclaration(ADecl: TLapeDeclaration); virtual;
    function HasSubDeclaration(AName: lpString; CheckParent: TInitBool): Boolean; overload; virtual;
    function HasSubDeclaration(ADecl: TLapeDeclaration; CheckParent: TInitBool): Boolean; overload; virtual;
    procedure ClearSubDeclarations; virtual;

    property ManagedDeclarations: TLapeDeclarationList read FManagedDecls write setManagedDecls;
  end;

const
  op_Invoke = op_Index;
  op_Label = op_Addr;

  {$IFNDEF FPC}
  LineEnding = {$IFDEF MSWINDOWS}#13#10{$ELSE}#10{$ENDIF};
  DirectorySeparator = PathDelim;
  {$ENDIF}

  {$IFDEF Lape_Unicode}
  ltString = ltUnicodeString;
  ltChar = ltWideChar;
  {$ELSE}
  ltString = ltAnsiString;
  ltChar = ltAnsiChar;
  {$ENDIF}

  {$IF SizeOf(NativeInt) = SizeOf(Int64)}
  ltNativeInt = ltInt64;
  ltNativeUInt = ltUInt64;
  {$ELSE}
  ltNativeInt = ltInt32;
  ltNativeUInt = ltUInt32;
  {$IFEND}

  ltSizeInt = ltNativeInt;


  {$IFDEF Lape_NoExtended}
  ltFloat = ltDouble;
  {$ELSE}
  ltFloat = ltExtended;
  {$ENDIF}

  LapeTypeSize: array[ELapeBaseType] of Integer = (
    -1,
    SizeOf(UInt8), SizeOf(Int8), SizeOf(UInt16), SizeOf(Int16), SizeOf(UInt32),
    SizeOf(Int32), SizeOf(UInt64), SizeOf(Int64),
    SizeOf(Currency), SizeOf(Single), SizeOf(Double), {$IFNDEF Lape_NoExtended}SizeOf(Extended),{$ENDIF}
    SizeOf(Boolean), SizeOf(ByteBool), SizeOf(WordBool), SizeOf(LongBool),
    SizeOf(AnsiChar), SizeOf(WideChar),
    SizeOf(ShortString), SizeOf(AnsiString), SizeOf(WideString), SizeOf(UnicodeString),
    SizeOf(Variant),
    SizeOf(ELapeSmallEnum), SizeOf(ELapeLargeEnum), SizeOf(TLapeSmallSet), SizeOf(TLapeLargeSet),
    SizeOf(Pointer),
    -1, -1,
    SizeOf(Pointer), -1,
    SizeOf(TCodePos), SizeOf(Pointer)
  );

  {$IF SizeOf(TCodePos) > SizeOf(Pointer)}
    {$MESSAGE Fatal 'TCodePos should be <= Pointer for universal methods'}
  {$IFEND}

  LapeBaseTypes = [Low(ELapeBaseType)..High(ELapeBaseType)];
  LapeIntegerTypes = [Low(LapeIntegerTypeRange)..High(LapeIntegerTypeRange)];
  LapeSignedIntegerTypes = [ltInt8, ltInt16, ltInt32, ltInt64];
  LapeUnsignedIntegerTypes = [ltUInt8, ltUInt16, ltUInt32, ltUInt64];

  LapeRealTypes = [ltCurrency..{$IFDEF Lape_NoExtended}ltDouble{$ELSE}ltExtended{$ENDIF}];
  LapeBoolTypes = [ltBoolean..ltLongBool];
  LapeStringTypes = [ltShortString..ltUnicodeString];
  LapeCharTypes = [ltAnsiChar..ltWideChar];
  LapeEnumTypes = [ltSmallEnum..ltLargeEnum] + LapeBoolTypes;
  LapeSetTypes = [ltSmallSet..ltLargeSet];
  LapeArrayTypes = [ltDynArray..ltStaticArray] + LapeStringTypes;
  LapeStructTypes = [ltRecord..ltUnion];
  LapeProcTypes = [ltScriptMethod..ltImportedMethod];
  LapeOrdinalTypes = LapeIntegerTypes + LapeBoolTypes + LapeCharTypes + LapeEnumTypes;
  LapeRefTypes = LapeArrayTypes - [ltShortString, ltStaticArray];
  LapePointerTypes = [ltPointer] + LapeProcTypes + LapeRefTypes;
  LapeStackTypes = LapeOrdinalTypes + LapeRealTypes + LapeSetTypes;
  LapeIfTypes = LapeOrdinalTypes + LapeStringTypes + LapePointerTypes + LapeRealTypes + [ltVariant, ltRecord];
  LapeNoInitTypes = LapeOrdinalTypes + LapeRealTypes + [ltUnknown, ltPointer, ltScriptMethod, ltImportedMethod, ltShortString];

  NullDocPos: TDocPos = (Line: 0; Col: 0; FileName: '');
  NullRange: TLapeRange = (Lo: 0; Hi: -1);

  UnaryOperators = [op_Addr, op_Deref, op_NOT, op_UnaryMinus, op_UnaryPlus];
  BinaryOperators = [op_AND, op_OR, op_XOR];
  CompareOperators = [op_cmp_Equal, op_cmp_GreaterThan, op_cmp_GreaterThanOrEqual, op_cmp_LessThan, op_cmp_LessThanOrEqual, op_cmp_NotEqual];


  CompoundOperators = [op_AssignPlus, op_AssignMinus, op_AssignDiv, op_AssignMul];
  AssignOperators = [op_Assign] + CompoundOperators;

  OverloadableOperators = [op_Assign, op_Plus, op_Minus, op_Multiply, op_Divide, op_DIV, op_Power, op_MOD, op_IN, op_IS, op_SHL, op_SHR] + CompareOperators + BinaryOperators + CompoundOperators;

  op_str: array[EOperator] of lpString = ('',
    '=', '>', '>=', '<', '<=', '<>', '@', 'and', ':=', '/=', '-=', '*=', '+=',
    '^', 'div', '/', '.' , 'in', 'is', '[', '-', 'mod', '*', 'not', 'or', '+',
    '**', 'shl', 'shr', 'xor', '-', '+'
  );
  op_name: array[EOperator] of lpString = ('',
    'EQ', 'GT', 'GTEQ', 'LT', 'LTEQ', 'NEQ', 'ADDR', 'AND', 'ASGN', 'DIVASGN', 'SUBASGN', 'MULASGN', 'ADDASGN',
    'DEREF', 'IDIV', 'DIV', 'DOT', 'IN', 'IS', 'IDX', 'SUB', 'MOD', 'MUL', 'NOT', 'OR', 'ADD',
    'POW', 'SHL', 'SHR', 'XOR', 'UMIN', 'UPOS'
  );

var
  lowUInt8: UInt8 = Low(UInt8);     highUInt8: UInt8 = High(UInt8);
  lowInt8: Int8 = Low(Int8);        highInt8: Int8 = High(Int8);
  lowUInt16: UInt16 = Low(UInt16);  highUInt16: UInt16 = High(UInt16);
  lowInt16: Int16 = Low(Int16);     highInt16: Int16 = High(Int16);
  lowUInt32: UInt32 = Low(UInt32);  highUInt32: UInt32 = High(UInt32);
  lowInt32: Int32 = Low(Int32);     highInt32: Int32 = High(Int32);
  lowUInt64: UInt64 = Low(UInt64);  highUInt64: UInt64 = High(UInt64);
  lowInt64: Int64 = Low(Int64);     highInt64: Int64 = High(Int64);

  LapeTypeLow: array[LapeIntegerTypeRange] of Pointer = (
    @lowUInt8, @lowInt8, @lowUInt16, @lowInt16, @lowUInt32, @lowInt32, @lowUInt64, @lowInt64
  );

  LapeTypeHigh: array[LapeIntegerTypeRange] of Pointer = (
    @highUInt8, @highInt8, @highUInt16, @highInt16, @highUInt32, @highInt32, @highUInt64, @highInt64
  );

// Names are compared ignoring the case of A..Z only. These hash, lower and compare them without making a copy.
function LapeHashAlpha(const Str: lpString): UInt32; {$IFDEF Lape_Inline}inline;{$ENDIF}
function LapeLowerCase(const Str: lpString): lpString; {$IFDEF Lape_Inline}inline;{$ENDIF}
function LapeSameString(const A, B: lpString): Boolean; {$IFDEF Lape_Inline}inline;{$ENDIF}
function LapeTypeToString(Token: ELapeBaseType): lpString;
function LapeOperatorToString(Token: EOperator): lpString;
function LapeMethodDefToString(Value: EMethodDef): lpString;

function PointerToString(const p: Pointer): lpString;

function VarTypeToVType(v: TVarType): SizeInt;
function VariantToVarRec(const v: Variant): TVarRec; overload;
function VariantToVarRec(const v: Variant; out Container: TVarRecContainer): TVarRec; overload;
function VariantArrToConstArr(v: array of Variant): TVarRecList;

procedure Swap(var A, B: Pointer); overload; {$IFDEF Lape_Inline}inline;{$ENDIF}
procedure Swap(var A, B: Boolean); overload; {$IFDEF Lape_Inline}inline;{$ENDIF}

function _IndexPointer(const Buf; const Len: SizeInt; const p: Pointer): Integer; {$IFDEF Lape_Inline}inline;{$ENDIF}

procedure _Reverse32(const Arr: PByte; const Len: SizeInt);
procedure _Reverse64(const Arr: PByte; const Len: SizeInt);
procedure _Reverse(const Arr: PByte; const ElSize, Len: SizeInt);

implementation

uses
  typinfo, variants, {$IFNDEF FPC}Generics.Defaults,{$ENDIF}
  lpmessages;

class function TDocPos.Create(ALine, ACol: UInt32; const AFileName: lpString): TDocPos;
begin
  Result.Line := ALine;
  Result.Col := ACol;
  Result.FileName := AFileName;
end;

// Code added by the host, such as addGlobalFunc, has a file name starting with '!'.
class function TDocPos.CreateInternal(const AName: lpString): TDocPos;
begin
  Result := TDocPos.Create(0, 0, '!' + AName);
end;

function TDocPos.isEmpty: Boolean;
begin
  Result := (Line = 0) or (Col = 0);
end;

function TDocPos.isInternal: Boolean;
begin
  Result := (FileName <> '') and (FileName[1] = '!');
end;

function LapeHashAlpha(const Str: lpString): UInt32;
var
  P, Last: PlpChar;
  c: UInt32;
begin
  {$UNDEF REDO_Q}{$IFOPT Q+}{$Q-}{$DEFINE REDO_Q}{$ENDIF}
  {$UNDEF REDO_R}{$IFOPT R+}{$R-}{$DEFINE REDO_R}{$ENDIF}
  Result := $811C9DC5;
  P := PlpChar(Str);
  Last := P + Length(Str);
  while (P < Last) do
  begin
    c := Ord(P^);
    if (c >= Ord('a')) and (c <= Ord('z')) then
      Dec(c, Ord('a') - Ord('A'));
    Result := (Result xor c) * $01000193;
    Inc(P);
  end;
  {$IFDEF REDO_Q}{$Q+}{$ENDIF}
  {$IFDEF REDO_R}{$R+}{$ENDIF}
end;

function LapeLowerCase(const Str: lpString): lpString;
var
  P, Last: PlpChar;
begin
  P := PlpChar(Str);
  Last := P + Length(Str);
  while (P < Last) and ((P^ < 'A') or (P^ > 'Z')) do
    Inc(P);
  if (P = Last) then
    Exit(Str);

  SetString(Result, PlpChar(Str), Length(Str));
  P := PlpChar(Result);
  Last := P + Length(Result);
  while (P < Last) do
  begin
    if (P^ >= 'A') and (P^ <= 'Z') then
      P^ := lpChar(Ord(P^) + (Ord('a') - Ord('A')));
    Inc(P);
  end;
end;

function LapeSameString(const A, B: lpString): Boolean;
var
  PA, PB, Last: PlpChar;
  c: UInt32;
begin
  if (Pointer(A) = Pointer(B)) then
    Exit(True);
  if (Length(A) <> Length(B)) then
    Exit(False);

  PA := PlpChar(A);
  PB := PlpChar(B);
  Last := PA + Length(A);
  while (PA < Last) do
  begin
    if (PA^ <> PB^) then
    begin
      c := Ord(PA^) or $20;
      if (c <> (Ord(PB^) or $20)) or (c < Ord('a')) or (c > Ord('z')) then
        Exit(False);
    end;
    Inc(PA);
    Inc(PB);
  end;
  Result := True;
end;

function LapeTypeToString(Token: ELapeBaseType): lpString;
begin
  Result := lpString(getEnumName(TypeInfo(ELapeBaseType), Ord(Token)));
  Delete(Result, 1, 2);
end;

function LapeOperatorToString(Token: EOperator): lpString;
begin
  Result := lpString(getEnumName(TypeInfo(EOperator), Ord(Token)));
  Delete(Result, 1, 3);
end;

function LapeMethodDefToString(Value: EMethodDef): lpString;
begin
  if Value = mdUnspecified then
    Result := 'Method'
  else
  begin
    Result := lpString(getEnumName(TypeInfo(EMethodDef), Ord(Value)));
    Delete(Result, 1, 2);
  end;
end;

function PointerToString(const p: Pointer): lpString;
begin
  if ((p = nil) or (PPointer(p)^ = nil)) then
    Result := 'nil'
  else
    Result := lpString('0x'+IntToHex(PtrUInt(p^), 1));
end;

function VarTypeToVType(v: TVarType): SizeInt;
begin
  case (v and VarTypeMask) of
    varSingle,
    varDouble:   Result := vtExtended;
    varCurrency: Result := vtCurrency;
    varOleStr:   Result := vtWideString;
    varUString:  Result := vtUnicodeString;
    varDispatch: Result := vtInterface;
    varBoolean:  Result := vtBoolean;
    varVariant:  Result := vtVariant;
    varSmallint,
    varShortInt,
    varByte,
    varWord,
    varLongWord,
    varInteger:  Result := vtInteger;
    varInt64:    Result := vtInt64;
    varString:   Result := vtString;
    {$IFDEF FPC}
    varDecimal:  Result := vtInteger;
    varQWord:    Result := vtQWord;
    {$ENDIF}
    else
      Result := vtVariant;
  end;
end;

function VariantToVarRec(const v: Variant): TVarRec;
begin
  Result.VType := VarTypeToVType(VarType(v));
  case Result.VType of
    vtInteger:       Result.VInteger := v;
    vtBoolean:       Result.VBoolean := v;
    vtAnsiString:    Result.VAnsiString := TVarData(v).VString;
    vtCurrency:      Result.VCurrency := @TVarData(v).VCurrency;
    vtVariant:       Result.VVariant := @v;
    vtInterface:     Result.VInterface := TVarData(v).VDispatch;
    vtWideString:    Result.VWideString := TVarData(v).VOleStr;
    vtUnicodeString: Result.VUnicodeString := TVarData(v).VUString;
    vtInt64:         Result.VInt64 := @TVarData(v).VInt64;
    {$IFDEF FPC}
    vtChar:          Result.VChar := v;
    vtWideChar:      Result.VWideChar := v;
    vtQWord:         Result.VQWord := @TVarData(v).VQWord;
    {$ENDIF}
    else VarCastError();
  end;
end;

function VariantToVarRec(const v: Variant; out Container: TVarRecContainer): TVarRec;
begin
  Container.CVar := v;
  Result.VType := VarTypeToVType(VarType(v));

  case Result.VType of
    vtExtended:
      begin
        Container.CExtended := Extended(Container.CVar);
        Result.VExtended := @Container.CExtended;
      end;
    vtString:
      begin
        Container.CShortString := ShortString(Container.CVar);
        Result.VString := @Container.CShortString;
      end;
    vtCurrency:
      begin
        Container.CCurrency := Currency(Container.CVar);
        Result.VCurrency := @Container.CCurrency;
      end;
    vtInt64:
      begin
        Container.CInt64 := Int64(Container.CVar);
        Result.VInt64 := @Container.CInt64;
      end;
    {$IFDEF FPC}
    vtQWord:
      begin
        Container.CQWord := QWord(Container.CVar);
        Result.VQWord := @Container.CQWord;
      end;
    {$ENDIF}
    else Result := VariantToVarRec(Container.CVar);
  end;
end;

function VariantArrToConstArr(v: array of Variant): TVarRecList;
var
  i: Integer;
begin
  SetLength(Result.VarRecs, Length(v));
  SetLength(Result.Containers, Length(v));

  for i := 0 to High(v) do
    Result.VarRecs[i] := VariantToVarRec(v[i], Result.Containers[i]);
end;

procedure Swap(var A, B: Pointer);
var
  C: Pointer;
begin
  C := A;
  A := B;
  B := C;
end;

procedure Swap(var A, B: Boolean);
var
  C: Boolean;
begin
  C := A;
  A := B;
  B := C;
end;

function _IndexPointer(const Buf; const Len: SizeInt; const p: Pointer): Integer;
{$IF (SizeOf(Pointer) = 8) and Declared(IndexQWord)}
begin
  Result := IndexQWord(Buf, Len, PtrUInt(p));
end;
{$ELSEIF (SizeOf(Pointer) = 4) and Declared(IndexDWord)}
begin
  Result := IndexDWord(Buf, Len, PtrUInt(p));
end;
{$ELSE}
var
  Lower, Upper: PPtrUInt;
begin
  Lower := @Buf;
  if (Len < 0) or (Len > High(PtrInt) div 4) or (Lower + Len < Lower) then
    Upper := PPtrUInt(High(PtrUInt) - PtrUInt(SizeOf(PtrUInt)))
  else
    Upper := Lower + Len;

  while (Lower < Upper) do
  begin
    if (Lower^ = PtrUInt(p)) then
      Exit(Lower - PPtrUInt(@Buf));
    Inc(Lower);
  end;

  Result := -1;
end;
{$ENDIF}

class procedure TLapeSorter{$IFNDEF FPC}<_T>{$ENDIF}.DoQuickSort(const Arr: PByte; const ElSize: SizeInt; var Weights: TWeightArr; iLo, iHi: SizeInt; const SortUp: Boolean);
var
  Lo, Hi: SizeInt;
  Mid, T: _T;
  Item: PByte;
  {$IFNDEF FPC}
  Comparer: IComparer<_T>;
  {$ENDIF}
begin
  Item := GetMemory(ElSize);

  {$IFNDEF FPC}
  Comparer := TComparer<_T>.Default();
  {$ENDIF}

  repeat
    Lo := iLo;
    Hi := iHi;
    Mid := Weights[(Lo + Hi) shr 1];
    repeat
      {$IFDEF FPC}
      if SortUp then
      begin
        while (Weights[Lo] < Mid) do Inc(Lo);
        while (Weights[Hi] > Mid) do Dec(Hi);
      end else
      begin
        while (Weights[Lo] > Mid) do Inc(Lo);
        while (Weights[Hi] < Mid) do Dec(Hi);
      end;
      {$ELSE}
      if SortUp then
      begin
        while Comparer.Compare(Weights[Lo], Mid) < 0 do Inc(Lo);
        while Comparer.Compare(Weights[Hi], Mid) > 0 do Dec(Hi);
      end else
      begin
        while Comparer.Compare(Weights[Lo], Mid) > 0 do Inc(Lo);
        while Comparer.Compare(Weights[Hi], Mid) < 0 do Dec(Hi);
      end;
      {$ENDIF}

      if (Lo <= Hi) then
      begin
        if (Lo <> Hi) then
        begin
          T := Weights[Lo];
          Weights[Lo] := Weights[Hi];
          Weights[Hi] := T;

          Move(Arr[Lo * ElSize], Item^, ElSize);
          Move(Arr[Hi * ElSize], Arr[Lo * ElSize], ElSize);
          Move(Item^, Arr[Hi * ElSize], ElSize);
        end;
        Inc(Lo);
        Dec(Hi);
      end;
    until Lo > Hi;

    // sort the smaller range recursively
    // sort the bigger range via the loop
    // Reasons: memory usage is O(log(n)) instead of O(n) and loop is faster than recursion
    if Hi - iLo < iHi - Lo then
    begin
      if iLo < Hi then
        DoQuickSort(Arr, ElSize, Weights, iLo, Hi, SortUp);
      iLo := Lo;
    end else
    begin
      if Lo < iHi then
        DoQuickSort(Arr, ElSize, Weights, Lo, iHi, SortUp);
      iHi := Hi;
    end;
  until iLo >= iHi;

  FreeMem(Item);
end;

class procedure TLapeSorter{$IFNDEF FPC}<_T>{$ENDIF}.QuickSort(const Arr: PByte; const ElSize, Len: SizeInt; var Weights: TWeightArr; const SortUp: Boolean);
begin
  if (Len <> Length(Weights)) then
    LapeExceptionFmt(lpeArrayLengthsDontMatch, [Format('%d,%d', [Len, Length(Weights)])]);

  if (Length(Weights) > 0) then
    DoQuickSort(Arr, ElSize, Weights, Low(Weights), High(Weights), SortUp);
end;

procedure _Reverse32(const Arr: PByte; const Len: SizeInt);
var
  Temp: Int32;
  Lo, Hi: PInt32;
begin
  if (Arr = nil) then
    Exit;

  Lo := PInt32(Arr);
  Hi := PInt32(Arr + (Len * SizeOf(Int32)));
  while (PtrUInt(Lo) < PtrUInt(Hi)) do
  begin
    Temp := Hi^;
    Hi^ := Lo^;
    Lo^ := Temp;

    Dec(Hi);
    Inc(Lo);
  end;
end;

procedure _Reverse64(const Arr: PByte; const Len: SizeInt);
var
  Temp: Int64;
  Lo, Hi: PInt64;
begin
  if (Arr = nil) then
    Exit;

  Lo := PInt64(Arr);
  Hi := PInt64(Arr + (Len * SizeOf(Int64)));
  while (PtrUInt(Lo) < PtrUInt(Hi)) do
  begin
    Temp := Hi^;
    Hi^ := Lo^;
    Lo^ := Temp;

    Dec(Hi);
    Inc(Lo);
  end;
end;

procedure _Reverse(const Arr: PByte; const ElSize, Len: SizeInt);
var
  T: PByte;
  Lo, Hi: PByte;
begin
  if (Arr <> nil) then
    case ElSize of
      SizeOf(Int32): _Reverse32(Arr, Len);
      SizeOf(Int64): _Reverse64(Arr, Len);
      else
      begin
        T := GetMemory(ElSize);

        Lo := Arr;
        Hi := Arr + (Len * ElSize);
        while (PtrUInt(Lo) < PtrUInt(Hi)) do
        begin
          Move(Hi^, T^, ElSize);
          Move(Lo^, Hi^, ElSize);
          Move(T^, Lo^, ElSize);

          Dec(Hi, ElSize);
          Inc(Lo, ElSize);
        end;

        FreeMem(T);
      end;
    end;
end;

function TLapeBaseClass._AddRef: Integer; {$IFDEF Interface_CDecl}cdecl{$ELSE}stdcall{$ENDIF};
begin
  Result := -1;
end;

function TLapeBaseClass._Release: Integer; {$IFDEF Interface_CDecl}cdecl{$ELSE}stdcall{$ENDIF};
begin
  Result := -1;
end;

constructor TLapeBaseClass.Create;
begin
  inherited;
end;

function TLapeBaseClass.QueryInterface({$IFDEF FPC}constref{$ELSE}const{$ENDIF} IID: TGUID; out Obj): HResult; {$IFDEF Interface_CDecl}cdecl{$ELSE}stdcall{$ENDIF};
begin
  if getInterface(IID, Obj) then
    Result := 0
  else
    Result := E_NOINTERFACE;
end;

function TLapeBaseClass.GetSelf: TLapeBaseClass;
begin
  Result := Self;
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.getItem(Index: Integer): _T;
begin
  if (Index > -1) and (Index < FCount) then
    Result := FItems[Index]
  else
    Result := InvalidVal;
end;

procedure TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.setItem(Index: Integer; Item: _T);
begin
  if (Index > -1) and (Index < FCount) then
    FItems[Index] := Item
  else
    LapeExceptionFmt(lpeInvalidIndex, [lpString(IntToStr(Index))]);
end;

constructor TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.Create(InvalidValue: _T; ADuplicates: TDuplicates);
begin
  inherited Create();

  InvalidVal := InvalidValue;
  FDuplicates := ADuplicates;

  Clear();
end;

procedure TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.Clear;
begin
  FItems := nil;
  FCount := 0;
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.Add(Item: _T): Integer;
var
  Len: Integer;
begin
  if (FDuplicates in [dupIgnore, dupError]) and ExistsItem(Item) then
    if (FDuplicates = dupError) then
      LapeExceptionFmt(lpeDuplicateDeclaration, ['_T'])
    else
      Exit(-1);

  Result := FCount;
  Inc(FCount);

  Len := Length(FItems);
  if (FCount > Len) then
  begin
    Len := Len + 2 + (Len div 2) + ((Len div 2) mod 2);
    SetLength(FItems, Len);
  end;

  FItems[Result] := Item;
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.Insert(Item: _T; Index: Integer): Integer;
begin
  Result := Add(Item);

  if (Result <> Index) and (Result > -1) then
  begin
    MoveItem(Result, Index);
    Result := Index;
  end;
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.Delete(Index: Integer): _T;
begin
  Result := InvalidVal;
  if (Index > -1) and (Index < FCount) then
  begin
    Result := FItems[Index];
    MoveItem(Index, FCount - 1);
    Dec(FCount);
  end
  else
    LapeExceptionFmt(lpeInvalidIndex, [lpString(IntToStr(Index))]);
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.DeleteItem(Item: _T): _T;
var
  Index: Integer;
begin
  Index := IndexOf(Item);
  if (Index > -1) then
    Result := Delete(Index)
  else
    Result := InvalidVal;
end;

procedure TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.MoveItem(AFrom, ATo: Integer);
var
  Item: _T;
begin
  if (AFrom = ATo) or
     (ATo   < 0) or (ATo   >= FCount)  or
     (AFrom < 0) or (AFrom >= FCount)
  then
    Exit;

  Item := FItems[AFrom];
  if (ATo > AFrom) then
    Move(FItems[AFrom + 1], FItems[AFrom], (ATo - AFrom) * SizeOf(_T))
  else
    Move(FItems[ATo], FItems[ATo + 1], (AFrom - ATo) * SizeOf(_T));
  Move(Item, FItems[ATo], SizeOf(_T));
end;

procedure TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.SwapItem(AFrom, ATo: Integer);
var
  c: _T;
begin
  if (AFrom = ATo) or
     (ATo   < 0) or (ATo   >= FCount)  or
     (AFrom < 0) or (AFrom >= FCount)
  then
    Exit;

  c := FItems[AFrom];
  FItems[AFrom] := FItems[ATo];
  FItems[ATo] := c;
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.IndicesOf(Item: _T): TIntegerArray;
var
  Index, Lo, Hi: Integer;
begin
  Result := nil;
  Lo := 0;
  Hi := FCount - 1;

  Index := IndexOf(Item, Lo, Hi);
  while (Index > -1) do
  begin
    SetLength(Result, Length(Result) + 1);
    Result[High(Result)] := Index;

    Lo := Index + 1;
    Index := IndexOf(Item, Lo, Hi);
  end;
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.IndexOf(Item: _T; Lo, Hi: Integer): Integer;
begin
  if (Lo < 0) or (Hi >= FCount) then
    Exit(-1);

  for Result := Lo to Hi do
    if CompareMem(@FItems[Result], @Item, SizeOf(_T)) then
      Exit;
  Result := -1;
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.IndexOf(Item: _T): Integer;
begin
  Result := IndexOf(Item, 0, FCount - 1);
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.ExistsItem(Item: _T): Boolean;
begin
  Result := (IndexOf(Item) > -1);
end;

procedure TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.ImportFromArray(Arr: TTArray);
begin
  FItems := Arr;
  FCount := Length(Arr);
end;

function TLapeList{$IFNDEF FPC}<_T>{$ENDIF}.ExportToArray: TTArray;
var
  i: Integer;
begin
  SetLength(Result, FCount);
  for i := 0 to FCount - 1 do
    Result[i] := FItems[i];
end;

function TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.getItem(AKey: lpString): _T;
begin
  Result := getItemI(IndexOfKey(AKey));
end;

procedure TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.setItem(AKey: lpString; Value: _T);
var
  Index: Integer;
begin
  Index := IndexOfKey(AKey);
  if (Index > -1) then
    FItems[Index].Value := Value
  else
    Add(AKey, Value);
end;

function TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.getItemI(Index: Integer): _T;
begin
  if (Index > -1) and (Index < FCount) then
    Result := FItems[Index].Value
  else
    Result := FInvalidVal;
end;

function TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.getKey(Index: Integer): lpString;
begin
  Result := FItems[Index].Key;
end;

constructor TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.Create(InvalidVal: _T);
begin
  inherited Create();

  FInvalidVal := InvalidVal;
end;

procedure TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.Add(AKey: lpString; Value: _T);
begin
  if (FCount = Length(FItems)) then
    SetLength(FItems, 4 + (FCount * 2));

  FItems[FCount].Key := UpperCase(AKey);
  FItems[FCount].Hash := LapeHashAlpha(AKey);
  FItems[FCount].Value := Value;
  Inc(FCount);
end;

function TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.IndexOfKey(AKey: lpString): Integer;
var
  Hash: UInt32;
begin
  Hash := LapeHashAlpha(AKey);
  for Result := 0 to FCount - 1 do
    if (FItems[Result].Hash = Hash) and LapeSameString(FItems[Result].Key, AKey) then
      Exit;
  Result := -1;
end;

function TLapeDictionary{$IFNDEF FPC}<_T>{$ENDIF}.ExistsKey(AKey: lpString): Boolean;
begin
  Result := IndexOfKey(AKey) > -1;
end;

procedure TLapeDeclarationList.AddToChain(Index: Integer);
var
  P: PInt32;
begin
  FNext[Index] := -1;
  if (FItems[Index].FName = '') then
    Exit;

  P := @FBuckets[FItems[Index].FNameHash and High(FBuckets)];
  while (P^ >= 0) do
    P := @FNext[P^];
  P^ := Index;
end;

procedure TLapeDeclarationList.Rebuild;
var
  i, Size: Integer;
begin
  Size := 8;
  while (Size < FCount * 2) do
    Size := Size * 2;

  SetLength(FBuckets, Size);
  for i := 0 to Size - 1 do
    FBuckets[i] := -1;
  SetLength(FNext, Length(FItems));
  for i := 0 to FCount - 1 do
    AddToChain(i);

  FNeedRebuild := False;
end;

function TLapeDeclarationList.Find(const Name: lpString; AClass: TLapeDeclarationClass): TLapeDeclaration;
var
  Hash: UInt32;
  i: Integer;
begin
  if FNeedRebuild then
    Rebuild();

  Hash := LapeHashAlpha(Name);
  i := FBuckets[Hash and High(FBuckets)];
  while (i >= 0) do
  begin
    Result := FItems[i];
    if (Result.FNameHash = Hash) and LapeSameString(Result.FName, Name) and ((AClass = nil) or (Result is AClass)) then
      Exit;
    i := FNext[i];
  end;

  Result := nil;
end;

procedure TLapeDeclarationList.NameChanged(Decl: TLapeDeclaration; OldHash: UInt32);
var
  P: PInt32;
  i: Integer;
begin
  if FNeedRebuild then
    Exit;

  P := @FBuckets[OldHash and High(FBuckets)];
  while (P^ >= 0) and (FItems[P^] <> Decl) do
    P := @FNext[P^];

  if (P^ >= 0) then
  begin
    i := P^;
    P^ := FNext[i];
  end else
    i := IndexOf(Decl); // was unnamed

  if (i >= 0) then
    AddToChain(i);
end;

function TLapeDeclarationList.getItem(Index: Integer): TLapeDeclaration;
begin
  if (Index >= 0) and (Index < FCount) then
    Result := FItems[Index]
  else
    Result := nil;
end;

constructor TLapeDeclarationList.Create;
begin
  inherited Create();

  FNeedRebuild := True;
end;

destructor TLapeDeclarationList.Destroy;
begin
  Clear();

  inherited;
end;

function TLapeDeclarationList.IndexOf(Decl: TLapeDeclaration): Integer;
begin
  if (FCount > 0) then
    Result := _IndexPointer(FItems[0], FCount, Decl)
  else
    Result := -1;
end;

procedure TLapeDeclarationList.Clear;
begin
  ClearSubDeclarations();
  ClearByClass(TLapeDeclaration);
end;

procedure TLapeDeclarationList.ClearByClass(AClass: TLapeDeclarationClass);
var
  i, Kept: Integer;
begin
  Kept := 0;
  for i := 0 to FCount - 1 do
    if (FItems[i] is AClass) then
    begin
      FItems[i].FList := nil;
      FItems[i].Free();
    end else
    begin
      FItems[Kept] := FItems[i];
      Inc(Kept);
    end;

  FCount := Kept;
  FNeedRebuild := True;
end;

procedure TLapeDeclarationList.ClearSubDeclarations;
var
  Decls: TLapeDeclArray;
  i: Integer;
begin
  Decls := GetByClass(TLapeManagingDeclaration, bFalse);
  for i := High(Decls) downto 0 do
    TLapeManagingDeclaration(Decls[i]).ClearSubDeclarations();
end;

procedure TLapeDeclarationList.Add(Decl: TLapeDeclaration);
begin
  if (Decl = nil) or (Decl.FList = Self) then
    Exit;
  if (Decl.FList <> nil) then
    Decl.FList.Extract(Decl);

  if (FCount = Length(FItems)) then
    SetLength(FItems, 4 + (Length(FItems) * 2));
  FItems[FCount] := Decl;
  Inc(FCount);
  Decl.FList := Self;

  if (not FNeedRebuild) then
    if (FCount * 2 > Length(FBuckets)) then
      FNeedRebuild := True
    else
    begin
      if (Length(FNext) < Length(FItems)) then
        SetLength(FNext, Length(FItems));
      AddToChain(FCount - 1);
    end;
end;

function TLapeDeclarationList.Contains(Decl: TLapeDeclaration; CheckParent: TInitBool): Boolean;
begin
  Result := (Decl.FList = Self);

  if (not Result) and (Parent <> nil) then
    if (CheckParent = bUnknown) then
      Result := Parent.Contains(Decl, bFalse)
    else if (CheckParent = bTrue) then
      Result := Parent.Contains(Decl, bTrue);
end;

function TLapeDeclarationList.Extract(Decl: TLapeDeclaration): TLapeDeclaration;
var
  i: Integer;
begin
  i := IndexOf(Decl);
  if (i < 0) then
    Exit(nil);

  if (i < FCount - 1) then
    Move(FItems[i + 1], FItems[i], (FCount - (i + 1)) * SizeOf(TLapeDeclaration));
  Dec(FCount);
  FNeedRebuild := True;
  Decl.FList := nil;
  Result := Decl;
end;

function TLapeDeclarationList.Get(Name: lpString; out Decl: TLapeDeclaration; CheckParent: TInitBool; AClass: TLapeDeclarationClass): Boolean;
begin
  Decl := nil;
  if (Name = '') then
    Exit(False);

  Decl := Find(Name, AClass);
  Result := (Decl <> nil);

  if (not Result) and (Parent <> nil) then
    if (CheckParent = bUnknown) then
      Result := Parent.Get(Name, Decl, bFalse, AClass)
    else if (CheckParent = bTrue) then
      Result := Parent.Get(Name, Decl, bTrue, AClass);
end;

function TLapeDeclarationList.GetByClass(AClass: TLapeDeclarationClass; CheckParent: TInitBool): TLapeDeclArray;
var
  i, Cur: Integer;
begin
  Cur := 0;
  SetLength(Result, FCount);
  for i := 0 to FCount - 1 do
    if (FItems[i] is AClass) then
    begin
      Result[Cur] := FItems[i];
      Inc(Cur);
    end;
  SetLength(Result, Cur);

  if (Result = nil) and (Parent <> nil) then
    if (CheckParent = bUnknown) then
      Result := Parent.GetByClass(AClass, bFalse)
    else if (CheckParent = bTrue) then
      Result := Parent.GetByClass(AClass, bTrue);
end;

function TLapeDeclaration.getDocPos: TDocPos;
begin
  Result := FDocPos;
end;

procedure TLapeDeclaration.setList(AList: TLapeDeclarationList);
begin
  if (AList <> nil) then
    AList.Add(Self)
  else if (FList <> nil) then
    FList.Extract(Self);
end;

procedure TLapeDeclaration.setName(const AName: lpString);
var
  OldHash: UInt32;
begin
  if (FName <> AName) then
  begin
    OldHash := FNameHash;

    FName := AName;
    FNameHash := LapeHashAlpha(FName);

    if (FList <> nil) then
      FList.NameChanged(Self, OldHash);
  end;
end;

constructor TLapeDeclaration.Create(AName: lpString = ''; AList: TLapeDeclarationList = nil);
begin
  inherited Create();

  if (AName <> '') then
    Name := AName;

  Used := duIgnore;

  setList(AList);
end;

destructor TLapeDeclaration.Destroy;
begin
  setList(nil);
  inherited;
end;

procedure TLapeDeclaration.AddHint(Typ: ELapeDeclarationHint; Msg: lpString);
begin
  Include(FHints.Types, Typ);
  if (Msg <> '') then
    FHints.Message := Msg;
end;

procedure TLapeDeclaration.CopyHints(From: TLapeDeclaration);
begin
  FHints := From.Hints;
end;

procedure TLapeDeclaration.WriteHints(Callback: TLapeDeclarationHintCallback; ADocPos: TDocPos);
begin
  Assert(HasHints());

  if (ldhDeprecated in FHints.Types) then
    if (FHints.Message <> '') then
      Callback('"%s" is deprecated: "%s"', [FName, FHints.Message], ADocPos)
    else
      Callback('"%s" is deprecated', [FName], ADocPos);

  if (ldhExperimental in FHints.Types) then
    Callback('"%s" is experimental', [FName], ADocPos);

  if (ldhUnImplemented  in FHints.Types) then
    Callback('"%s" is unimplemented', [FName], ADocPos);
end;

function TLapeDeclaration.HasHints: Boolean;
begin
  Result := FHints.Types <> [];
end;

function TLapeDeclaration.HasDocPos: Boolean;
begin
  Result := not FDocPos.isEmpty();
end;

constructor TLapeManagingDeclaration.Create(AName: lpString = ''; AList: TLapeDeclarationList = nil);
begin
  inherited;
  FreeDecls := True;
  FManagedDecls := TLapeDeclarationList.Create();
end;

destructor TLapeManagingDeclaration.Destroy;
begin
  if FreeDecls then
    FManagedDecls.Free();
  inherited;
end;

procedure TLapeManagingDeclaration.setManagedDecls(ADecls: TLapeDeclarationList; DoManage: Boolean);
begin
  Assert(ADecls <> nil);
  if FreeDecls then
    FManagedDecls.Free();
  FManagedDecls := ADecls;
  FreeDecls := DoManage;
end;

procedure TLapeManagingDeclaration.setManagedDecls(ADecls: TLapeDeclarationList);
begin
  setManagedDecls(ADecls, False);
end;

procedure TLapeManagingDeclaration.inheritManagedDecls(ADecls: TLapeManagingDeclaration; AReplace: Boolean = False);
begin
  Assert(ADecls <> nil);
  Assert(ADecls.ManagedDeclarations <> nil);

  if AReplace then
    setManagedDecls(ADecls.ManagedDeclarations)
  else
    FManagedDecls.Parent := ADecls.ManagedDeclarations;
end;

procedure TLapeManagingDeclaration.addSubDeclaration(ADecl: TLapeDeclaration);
begin
  FManagedDecls.Add(ADecl);
end;

function TLapeManagingDeclaration.HasSubDeclaration(AName: lpString; CheckParent: TInitBool): Boolean;
var
  Decl: TLapeDeclaration;
begin
  Result := FManagedDecls.Get(AName, Decl, CheckParent);
end;

function TLapeManagingDeclaration.HasSubDeclaration(ADecl: TLapeDeclaration; CheckParent: TInitBool): Boolean;
begin
  Result := FManagedDecls.Contains(ADecl, CheckParent);
end;

procedure TLapeManagingDeclaration.ClearSubDeclarations;
begin
  FManagedDecls.Clear();
end;

end.


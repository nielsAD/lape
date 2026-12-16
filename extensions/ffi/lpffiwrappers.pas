{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  Wrappers for calling native methods from Lape (import) and Lape methods from native code (export), using libffi.
}
unit lpffiwrappers;

{$I lape.inc}

interface

uses
  SysUtils, ffi,
  lptypes, lpvartypes, lpcompiler, lpinterpreter;

type
  // A result on its way to or from libffi: a full ffi_arg or a long double.
  TFFIResBuffer = array[0..1] of UInt64;

  // The libffi type of a Lape type.
  TLapeFFIType = class(TLapeBaseClass)
  protected
    FTyp: TFFIType;
    FElems: array of PFFIType;
    FOwned: array of TLapeFFIType;

    procedure Clear;
    procedure AddElem(Elem: TLapeFFIType; Own: Boolean);
    procedure AddBytes(Count: SizeInt);
    procedure MakeStruct;
    function TryRecordFields(VarType: TLapeType): Boolean;
  public
    constructor Create(const Typ: TFFIType); reintroduce; overload;
    constructor Create(VarType: TLapeType); reintroduce; overload;
    destructor Destroy; override;

    function PTyp: PFFIType;
  end;

  TLapeFFIParam = record
    VarType: TLapeType;
    Typ: TLapeFFIType;      // What libffi gets: the value, or a pointer to it.
    NativeRef: Boolean;     // libffi gets a pointer to the value.
    LapeRef: Boolean;       // Lape's frame holds a pointer to the value.
    Size: SizeInt;          // The value's size in Lape's frame.
    Assign: TLapeEvalProc;  // Copies managed values into Lape's frame.
  end;

  // How a Lape method is called through libffi, in both directions. Reference counted, so closures can share it.
  TLapeFFISignature = class(TLapeBaseClass)
  protected
    FRefCount: Integer;
    FABI: TFFIABI;
    FCif: TFFICif;
    FArgTypes: array of PFFIType;
    FParams: array of TLapeFFIParam;
    FRes: record
      Present: Boolean;
      Typ: TLapeFFIType;    // nil when there is none or it's hidden.
      HiddenIndex: Integer; // Where libffi has the hidden result pointer, or -1.
      FromFFI, ToFFI: TLapeEvalProc;
    end;
    FFrameSize: SizeInt;

    function NativeIndex(i: Integer): Integer;
    procedure AddParam(const Param: TLapeParameter; LapeRef: Boolean);
    procedure SetResult(Res: TLapeType; ImplicitSelf: Boolean);
  public
    constructor Create(Header: TLapeType_Method; ABI: TFFIABI); reintroduce;
    destructor Destroy; override;

    function Ref: TLapeFFISignature;
    procedure Release;

    procedure CheckLapeCallable;
    procedure CallNative(Func: Pointer; Params: PPointerArray; Res: Pointer);
    procedure CallLape(Runner: TLapeCodeRunner; CodePos: TCodePos; Args: PPointerArray; Res: Pointer);

    property ABI: TFFIABI read FABI;
    property HasResult: Boolean read FRes.Present;
  end;

  // A native function pointer that calls Invoke.
  TLapeFFIClosure = class(TLapeBaseClass)
  protected
    FClosure: PFFIClosure;
    FFunc: Pointer;
    FSignature: TLapeFFISignature;

    procedure Prepare(var Cif: TFFICif);
    procedure Invoke(Res: Pointer; Args: PPointerArray); virtual; abstract;
  public
    constructor Create(ASignature: TLapeFFISignature); reintroduce;
    destructor Destroy; override;

    property Func: Pointer read FFunc;
    property Signature: TLapeFFISignature read FSignature;
  end;

  // Lets Lape call a native function: Func is a Lape imported method.
  TImportClosure = class(TLapeFFIClosure)
  protected
    FNativeFunc: Pointer;
    procedure Invoke(Res: Pointer; Args: PPointerArray); override;
  public
    constructor Create(ANativeFunc: Pointer; ASignature: TLapeFFISignature); reintroduce;
    constructor CreateFrom(Template: TImportClosure; ANativeFunc: Pointer);

    property NativeFunc: Pointer read FNativeFunc;
  end;

  // Lets native code call a Lape method: Func is a native function.
  TExportClosure = class(TLapeFFIClosure)
  protected
    FRunner: TLapeCodeRunner;
    FOwnsRunner: Boolean;
    FCodePos: TCodePos;
    procedure Invoke(Res: Pointer; Args: PPointerArray); override;
  public
    constructor Create(Emitter: TLapeCodeEmitter; ACodePos: TCodePos; ASignature: TLapeFFISignature); reintroduce;
    constructor CreateFrom(Template: TExportClosure; ACodePos: TCodePos);
    destructor Destroy; override;

    property CodePos: TCodePos read FCodePos;
  end;

const
  lpeCannotPrepare   = 'Cannot prepare libffi call';
  lpeUnsupportedType = 'Type "%s" cannot be used in this FFI context';
  lpeTooManyParams   = 'FFI methods can have at most %d parameters';

  // So the arguments fit in a fixed array.
  FFIMaxParams = 64;

  FFI_LAPE_ABI = {$IF DEFINED(Lape_CDECL) AND DECLARED(FFI_CDECL)}FFI_CDECL{$ELSE}FFI_DEFAULT_ABI{$IFEND};

// These return nil if the header can't be used with libffi.
function LapeImportWrapper(Func: Pointer; Header: TLapeType_Method; ABI: TFFIABI = FFI_DEFAULT_ABI): TImportClosure; overload;
function LapeImportWrapper(Func: Pointer; Compiler: TLapeCompiler; Header: lpString; ABI: TFFIABI = FFI_DEFAULT_ABI): TImportClosure; overload;
function LapeExportWrapper(Emitter: TLapeCodeEmitter; Func: TCodePos; Header: TLapeType_Method; ABI: TFFIABI = FFI_DEFAULT_ABI): TExportClosure; overload;
function LapeExportWrapper(Func: TLapeGlobalVar; ABI: TFFIABI = FFI_DEFAULT_ABI): TExportClosure; overload;

function _ParseMethodHeader(Compiler: TLapeCompiler; Header: lpString): TLapeType_Method;

implementation

uses
  lpmessages, lpparser, lpeval, lpvartypes_array, lpvartypes_record, lpffi;

// Like in FPC, Currency is passed as an Int64, but on x86 (except Win64) it's returned on the x87 stack.
{$IF DEFINED(CPU86) OR (DEFINED(CPUX86_64) AND DEFINED(FPC) AND (NOT DEFINED(MSWINDOWS)))}
  {$DEFINE CurrencyResultInX87}

  procedure _Int64FromExtended(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
  begin
    PInt64(Dest)^ := Round(PExtended(Left)^);
  end;

  procedure _Int64ToExtended(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
  begin
    PExtended(Dest)^ := PInt64(Left)^;
  end;
{$IFEND}

{$IF SizeOf(ffi_arg) <> SizeOf(NativeUInt)}
  {$ERROR ffi_arg must be a NativeUInt}
{$IFEND}

// Sizes passed in a single register.
function IsRegSize(Size: SizeInt): Boolean;
begin
  Result := (Size = SizeOf(UInt8)) or (Size = SizeOf(UInt16)) or (Size = SizeOf(UInt32)) or (Size = SizeOf(UInt64));
end;

// A method of object is a record of code and data, like TMethod.
function IsMethodOfObject(VarType: TLapeType): Boolean;
begin
  if (VarType is TLapeType_NativeMethod) then
    VarType := TLapeType_NativeMethod(VarType).Header;
  Result := MethodOfObject(VarType);
end;

// The base type that decides how a type is passed.
function PassType(VarType: TLapeType): ELapeBaseType;
begin
  if IsMethodOfObject(VarType) then
    Result := ltRecord
  else
    Result := VarType.BaseType;
end;

// How parameters and results are passed on each platform, like FPC does. Only for parameters passed by value and
// results that don't need finalization, the others always go by reference.
{$IF DEFINED(CPUX86_64) AND DEFINED(MSWINDOWS)}
  // Win64: only values of 1, 2, 4 or 8 bytes go by value.
  function ParamByRef(VarType: TLapeType; IsConst: Boolean; ABI: TFFIABI): Boolean;
  begin
    case PassType(VarType) of
      ltShortString, ltLargeSet, ltStaticArray, ltVariant: Result := True;
      ltRecord: Result := IsConst or (not IsRegSize(VarType.Size));
      else Result := not IsRegSize(VarType.Size);
    end;
  end;

  function ResultByRef(VarType: TLapeType; ABI: TFFIABI): Boolean;
  begin
    case PassType(VarType) of
      ltShortString, ltLargeSet, ltStaticArray: Result := True;
      ltRecord: Result := not IsRegSize(VarType.Size);
      else Result := False;
    end;
  end;
{$ELSEIF DEFINED(CPUX86_64)}
  // SysV x86_64: records of up to 16 bytes go in registers.
  function ParamByRef(VarType: TLapeType; IsConst: Boolean; ABI: TFFIABI): Boolean;
  begin
    case PassType(VarType) of
      ltShortString, ltLargeSet, ltStaticArray, ltVariant: Result := True;
      ltRecord: Result := IsConst and (VarType.Size > 16);
      else Result := False;
    end;
  end;

  function ResultByRef(VarType: TLapeType; ABI: TFFIABI): Boolean;
  begin
    case PassType(VarType) of
      ltShortString, ltLargeSet, ltStaticArray: Result := True;
      ltRecord: Result := VarType.Size > 16;
      else Result := False;
    end;
  end;
{$ELSEIF DEFINED(CPUAARCH64)}
  // AArch64: const records only go by reference when managed. Results are returned as in C, so large ones by a
  // pointer in x8.
  function ParamByRef(VarType: TLapeType; IsConst: Boolean; ABI: TFFIABI): Boolean;
  begin
    case PassType(VarType) of
      ltShortString, ltLargeSet: Result := True;
      ltRecord: Result := IsConst and VarType.NeedFinalization and (VarType.Size > 8);
      ltStaticArray: Result := IsConst or (VarType.Size > 16);
      else Result := False;
    end;
  end;

  function ResultByRef(VarType: TLapeType; ABI: TFFIABI): Boolean;
  begin
    Result := False;
  end;
{$ELSEIF DEFINED(CPU86)}
  // i386: depends on the calling convention.
  function ParamByRef(VarType: TLapeType; IsConst: Boolean; ABI: TFFIABI): Boolean;
  begin
    if (ABI in [FFI_CDECL, FFI_MS_CDECL]) then
      Exit(PassType(VarType) in [ltShortString, ltStaticArray]);

    case PassType(VarType) of
      ltShortString, ltLargeSet: Result := True;
      ltRecord: Result := (IsConst or (ABI in [FFI_REGISTER, FFI_PASCAL, FFI_FASTCALL])) and (VarType.Size > 4);
      ltStaticArray: Result := (ABI in [FFI_REGISTER, FFI_PASCAL, FFI_FASTCALL]) and (VarType.Size > 4);
      ltVariant: Result := (ABI = FFI_REGISTER) or ((ABI = FFI_STDCALL) and IsConst);
      else Result := False;
    end;
  end;

  // Methods of object aren't returned in registers like small records are.
  function ResultByRef(VarType: TLapeType; ABI: TFFIABI): Boolean;
  begin
    if IsMethodOfObject(VarType) then
      Exit(True);

    case PassType(VarType) of
      ltShortString, ltLargeSet, ltStaticArray: Result := True;
      ltRecord:
        case ABI of
          FFI_PASCAL: Result := True;
          FFI_STDCALL, FFI_REGISTER: Result := not (VarType.Size in [1, 2, 4]);
          else Result := not IsRegSize(VarType.Size);
        end;
      else Result := False;
    end;
  end;
{$ELSEIF DEFINED(CPUARM)}
  function ParamByRef(VarType: TLapeType; IsConst: Boolean; ABI: TFFIABI): Boolean;
  begin
    case PassType(VarType) of
      ltShortString, ltLargeSet: Result := True;
      ltRecord: Result := IsConst and (VarType.Size > 4) and (not ((ABI = FFI_CDECL) and (VarType.Size = 8)));
      else Result := False;
    end;
  end;

  function ResultByRef(VarType: TLapeType; ABI: TFFIABI): Boolean;
  begin
    Result := PassType(VarType) in [ltShortString, ltLargeSet, ltStaticArray];
  end;
{$ELSE}
  {$ERROR FFI parameter passing is unknown for this platform}
{$IFEND}

// The result's libffi type, and how to convert from (import) and to (export) what libffi uses for it.
function ResultToFFI(Res: TLapeType; out FromFFI, ToFFI: TLapeEvalProc): TLapeFFIType;
begin
  FromFFI := nil;
  ToFFI := nil;

  case Res.BaseType of
    {$IFDEF CurrencyResultInX87}
    // The x87 holds the Int64, which libffi sees as a long double.
    ltCurrency:
      begin
        FromFFI := @_Int64FromExtended;
        ToFFI := @_Int64ToExtended;
        Exit(TLapeFFIType.Create(ffi_type_longdouble));
      end;
    {$ENDIF}
    {$IFNDEF Lape_NoExtended}
    // libffi's long double can be larger than Extended.
    ltExtended: FromFFI := LapeEval_GetProc(op_Assign, ltExtended, ltExtended);
    {$ENDIF}
    else
      // libffi uses a full ffi_arg for integers, which is a NativeUInt.
      if (Res.BaseIntType <> ltUnknown) and (Res.Size < SizeOf(NativeInt)) then
      begin
        FromFFI := LapeEval_GetProc(op_Assign, Res.BaseIntType, ltNativeUInt);
        ToFFI := LapeEval_GetProc(op_Assign, ltNativeUInt, Res.BaseIntType);
      end;
  end;

  if (not ValidEvalFunction(FromFFI)) then
    FromFFI := nil;
  if (not ValidEvalFunction(ToFFI)) then
    ToFFI := nil;

  Result := TLapeFFIType.Create(Res);
end;

type
  __LapeCompiler = class(TLapeCompiler);
function _ParseMethodHeader(Compiler: TLapeCompiler; Header: lpString): TLapeType_Method;
var
  c: __LapeCompiler absolute Compiler;
  s: lpString;
  OldState: Pointer;
begin
  Assert(Compiler <> nil);
  Assert(Header <> '');

  OldState := c.getTempTokenizerState(Header + ';', 'ffi');
  try
    c.Expect([tk_kw_Function, tk_kw_Procedure, tk_kw_Property, tk_kw_Operator]);
    Result := c.ParseMethodHeader(s, False);

    if (Result = nil) then
      LapeException(lpeInvalidEvaluation);
  finally
    c.resetTokenizerState(OldState);
  end;
end;

procedure TLapeFFIType.Clear;
var
  i: Integer;
begin
  for i := 0 to High(FOwned) do
    FOwned[i].Free();

  FOwned := nil;
  FElems := nil;
  FTyp := ffi_type_void;
end;

procedure TLapeFFIType.AddElem(Elem: TLapeFFIType; Own: Boolean);
begin
  SetLength(FElems, Length(FElems) + 1);
  FElems[High(FElems)] := Elem.PTyp;

  if Own then
  begin
    SetLength(FOwned, Length(FOwned) + 1);
    FOwned[High(FOwned)] := Elem;
  end;
end;

procedure TLapeFFIType.AddBytes(Count: SizeInt);
var
  i: Integer;
  Elem: TLapeFFIType;
begin
  Elem := TLapeFFIType.Create(ffi_type_uint8);
  for i := 0 to Count - 1 do
    AddElem(Elem, i = 0);
end;

// Makes a struct of the added elements. libffi works out its size and alignment.
procedure TLapeFFIType.MakeStruct;
begin
  SetLength(FElems, Length(FElems) + 1);
  FElems[High(FElems)] := nil;

  FillChar(FTyp, SizeOf(FTyp), 0);
  FTyp._type := Ord(FFI_CTYPE_STRUCT);
  FTyp.elements := @FElems[0];
end;

// Field by field, so libffi puts float fields in float registers. Fails if libffi would lay the fields out differently
// (packed records).
function TLapeFFIType.TryRecordFields(VarType: TLapeType): Boolean;
var
  i, Pos: SizeInt;
  Elem: PFFIType;
  Cif: TFFICif;
  Fields: TRecordFieldMap;
begin
  Fields := TLapeType_Record(VarType).FieldMap;
  try
    for i := 0 to Fields.Count - 1 do
      AddElem(TLapeFFIType.Create(Fields.ItemsI[i].FieldType), True);
  except
    Clear();
    Exit(False);
  end;
  MakeStruct();

  Result := (ffi_prep_cif(Cif, FFI_DEFAULT_ABI, 0, @FTyp, nil) = FFI_OK) and (SizeInt(FTyp.size) = VarType.Size);

  Pos := 0;
  for i := 0 to Fields.Count - 1 do
    if Result then
    begin
      Elem := FElems[i];
      Pos := (Pos + Elem^.alignment - 1) div Elem^.alignment * Elem^.alignment;
      Result := Pos = Fields.ItemsI[i].Offset;
      Inc(Pos, Elem^.size);
    end;

  if (not Result) then
    Clear();
end;

constructor TLapeFFIType.Create(const Typ: TFFIType);
begin
  inherited Create();
  FTyp := Typ;
end;

constructor TLapeFFIType.Create(VarType: TLapeType);

  function IntType(BaseType: ELapeBaseType): TFFIType;
  begin
    case BaseType of
      ltUInt8:  Result := ffi_type_uint8;
      ltInt8:   Result := ffi_type_sint8;
      ltUInt16: Result := ffi_type_uint16;
      ltInt16:  Result := ffi_type_sint16;
      ltUInt32: Result := ffi_type_uint32;
      ltInt32:  Result := ffi_type_sint32;
      ltUInt64: Result := ffi_type_uint64;
      ltInt64:  Result := ffi_type_sint64;
      else      Result := ffi_type_void;
    end;
  end;

  procedure StaticArray(VarType: TLapeType_StaticArray);
  var
    i: Integer;
    Elem: TLapeFFIType;
  begin
    if (VarType.Range.Lo > VarType.Range.Hi) then
      LapeException(lpeInvalidCast);

    Elem := TLapeFFIType.Create(VarType.PType);
    for i := 0 to VarType.Range.Hi - VarType.Range.Lo do
      AddElem(Elem, i = 0);
  end;

  // As its largest field.
  procedure Union(VarType: TLapeType_Union);
  var
    i, m: Integer;
  begin
    if (VarType.FieldMap.Count < 1) then
      LapeException(lpeInvalidCast);

    m := 0;
    for i := 1 to VarType.FieldMap.Count - 1 do
      if (VarType.FieldMap.ItemsI[i].FieldType.Size > VarType.FieldMap.ItemsI[m].FieldType.Size) then
        m := i;

    AddElem(TLapeFFIType.Create(VarType.FieldMap.ItemsI[m].FieldType), True);
  end;

begin
  inherited Create();
  FTyp := ffi_type_void;
  if (VarType = nil) or (VarType.Size <= 0) then
    Exit;

  if (VarType.BaseIntType <> ltUnknown) then
    FTyp := IntType(VarType.BaseIntType)
  else if IsMethodOfObject(VarType) then
  begin
    AddElem(TLapeFFIType.Create(ffi_type_pointer), True);
    AddElem(TLapeFFIType.Create(ffi_type_pointer), True);
    MakeStruct();
  end
  else if (VarType.BaseType in LapePointerTypes) or (VarType is TLapeType_NativeMethod) then
    FTyp := ffi_type_pointer
  else
    case VarType.BaseType of
      ltSingle:   FTyp := ffi_type_float;
      ltDouble:   FTyp := ffi_type_double;
      ltCurrency: FTyp := ffi_type_sint64;
      {$IFNDEF Lape_NoExtended}
      ltExtended: FTyp := ffi_type_longdouble;
      {$ENDIF}
      ltSmallEnum,
      ltLargeEnum,
      ltSmallSet: FTyp := IntType(DetermineIntType(VarType.Size, False));
      ltShortString,
      ltVariant,
      ltLargeSet:
        begin
          AddBytes(VarType.Size);
          MakeStruct();
        end;
      ltStaticArray:
        begin
          StaticArray(VarType as TLapeType_StaticArray);
          MakeStruct();
        end;
      ltRecord:
        begin
          if (TLapeType_Record(VarType).FieldMap.Count < 1) then
            LapeException(lpeInvalidCast);
          if (not TryRecordFields(VarType)) then
          begin
            AddBytes(VarType.Size);
            MakeStruct();
          end;
        end;
      ltUnion:
        begin
          Union(VarType as TLapeType_Union);
          MakeStruct();
        end;
      else
        LapeExceptionFmt(lpeUnsupportedType, [VarType.AsString]);
    end;
end;

destructor TLapeFFIType.Destroy;
begin
  Clear();
  inherited;
end;

function TLapeFFIType.PTyp: PFFIType;
begin
  Result := @FTyp;
end;

// Where libffi has parameter i.
function TLapeFFISignature.NativeIndex(i: Integer): Integer;
begin
  Result := i;
  if (FRes.HiddenIndex >= 0) and (i >= FRes.HiddenIndex) then
    Inc(Result);
end;

procedure TLapeFFISignature.AddParam(const Param: TLapeParameter; LapeRef: Boolean);
var
  p: TLapeFFIParam;
begin
  p.VarType := Param.VarType;
  p.Typ := nil;
  p.NativeRef := (Param.VarType = nil) or (Param.ParType in Lape_RefParams) or
                 ParamByRef(Param.VarType, Param.ParType in Lape_ConstParams, FABI);
  p.LapeRef := LapeRef or (Param.VarType = nil) or (Param.ParType in Lape_RefParams);
  p.Size := 0;
  p.Assign := nil;

  if p.LapeRef then
    Inc(FFrameSize, SizeOf(Pointer))
  else
  begin
    p.Size := Param.VarType.Size;
    Inc(FFrameSize, p.Size);

    if (p.Size = LapeTypeSize[Param.VarType.BaseType]) then
    begin
      p.Assign := LapeEval_GetProc(op_Assign, Param.VarType.BaseType, Param.VarType.BaseType);
      if (not ValidEvalFunction(p.Assign)) then
        p.Assign := nil;
    end;
  end;

  SetLength(FParams, Length(FParams) + 1);
  FParams[High(FParams)] := p;

  if p.NativeRef then
    FParams[High(FParams)].Typ := TLapeFFIType.Create(ffi_type_pointer)
  else
    FParams[High(FParams)].Typ := TLapeFFIType.Create(Param.VarType);
end;

procedure TLapeFFISignature.SetResult(Res: TLapeType; ImplicitSelf: Boolean);
begin
  FRes.HiddenIndex := -1;
  FRes.Present := Res <> nil;
  if (not FRes.Present) then
    Exit;
  Inc(FFrameSize, SizeOf(Pointer));

  // Returned by a hidden pointer parameter: first, after Self, or last for Delphi's own conventions.
  if Res.NeedFinalization or ResultByRef(Res, FABI) then
  begin
    {$IF DECLARED(FFI_REGISTER) AND DECLARED(FFI_PASCAL) AND DECLARED(FFI_FASTCALL)}
    if (FABI in [FFI_REGISTER, FFI_PASCAL, FFI_FASTCALL]) then
      FRes.HiddenIndex := Length(FParams)
    else
    {$IFEND}
    if ImplicitSelf then
    begin
      Assert(FParams[0].NativeRef);
      FRes.HiddenIndex := 1;
    end
    else
      FRes.HiddenIndex := 0;
  end
  else
  begin
    FRes.Typ := ResultToFFI(Res, FRes.FromFFI, FRes.ToFFI);
    Assert(({$IFNDEF FPC}@{$ENDIF}FRes.FromFFI = nil) or (FRes.Typ.PTyp^.size <= SizeOf(TFFIResBuffer)));
    Assert(({$IFNDEF FPC}@{$ENDIF}FRes.ToFFI = nil) or (Res.Size <= SizeOf(TFFIResBuffer)));
  end;
end;

constructor TLapeFFISignature.Create(Header: TLapeType_Method; ABI: TFFIABI);
var
  i: Integer;
  SelfParam: TLapeParameter;
  ResType: PFFIType;
  ArgTypes: Pointer;
begin
  Assert(Header <> nil);
  Assert(FFILoaded());
  inherited Create();

  FRefCount := 1;
  FABI := ABI;

  if MethodOfObject(Header) then
  begin
    SelfParam := NullParameter;
    if (Header is TLapeType_MethodOfType) then
    begin
      SelfParam.ParType := TLapeType_MethodOfType(Header).SelfParam;
      SelfParam.VarType := TLapeType_MethodOfType(Header).ObjectType;
    end
    else
      SelfParam.ParType := Lape_SelfParam;
    AddParam(SelfParam, True);
  end;

  for i := 0 to Header.Params.Count - 1 do
    AddParam(Header.Params[i], False);
  if (Length(FParams) > FFIMaxParams) then
    LapeExceptionFmt(lpeTooManyParams, [FFIMaxParams]);

  SetResult(Header.Res, MethodOfObject(Header));

  if (FRes.HiddenIndex >= 0) then
  begin
    SetLength(FArgTypes, Length(FParams) + 1);
    FArgTypes[FRes.HiddenIndex] := @ffi_type_pointer;
  end
  else
    SetLength(FArgTypes, Length(FParams));

  for i := 0 to High(FParams) do
    FArgTypes[NativeIndex(i)] := FParams[i].Typ.PTyp;

  if (FRes.Typ <> nil) then
    ResType := FRes.Typ.PTyp
  else
    ResType := @ffi_type_void;

  if (Length(FArgTypes) > 0) then
    ArgTypes := @FArgTypes[0]
  else
    ArgTypes := nil;

  if (ffi_prep_cif(FCif, FABI, Length(FArgTypes), ResType, ArgTypes) <> FFI_OK) then
    LapeException(lpeCannotPrepare);
end;

destructor TLapeFFISignature.Destroy;
var
  i: Integer;
begin
  FRes.Typ.Free();
  for i := 0 to High(FParams) do
    FParams[i].Typ.Free();

  inherited;
end;

function TLapeFFISignature.Ref: TLapeFFISignature;
begin
  Inc(FRefCount);
  Result := Self;
end;

procedure TLapeFFISignature.Release;
begin
  Dec(FRefCount);
  if (FRefCount = 0) then
    Free();
end;

// Lape can only copy managed values into its frame when it has an assign for them.
procedure TLapeFFISignature.CheckLapeCallable;
var
  i: Integer;
begin
  for i := 0 to High(FParams) do
    with FParams[i] do
      if (not LapeRef) and ({$IFNDEF FPC}@{$ENDIF}Assign = nil) and VarType.NeedFinalization then
        LapeExceptionFmt(lpeUnsupportedType, [VarType.AsString]);
end;

// Calls native code with Lape's parameters.
procedure TLapeFFISignature.CallNative(Func: Pointer; Params: PPointerArray; Res: Pointer);
var
  i: Integer;
  Args: array[0..FFIMaxParams] of Pointer; // and the hidden result
  Buffer: TFFIResBuffer;
begin
  for i := 0 to High(FParams) do
    if FParams[i].NativeRef then
      Args[NativeIndex(i)] := @Params^[i]
    else
      Args[NativeIndex(i)] := Params^[i];

  if (FRes.HiddenIndex >= 0) then
    Args[FRes.HiddenIndex] := @Res;

  if ({$IFNDEF FPC}@{$ENDIF}FRes.FromFFI = nil) then
    ffi_call(FCif, Func, Res, @Args[0])
  else
  begin
    ffi_call(FCif, Func, @Buffer, @Args[0]);
    FRes.FromFFI(Res, @Buffer, nil);
  end;
end;

// Runs Lape code with native code's arguments, written straight into the runner's frame.
procedure TLapeFFISignature.CallLape(Runner: TLapeCodeRunner; CodePos: TCodePos; Args: PPointerArray; Res: Pointer);
var
  i: Integer;
  Value: Pointer;
  Frame, p: PByte;
  Buffer: TFFIResBuffer;
begin
  Frame := Runner.FrameStart(FFrameSize);

  p := Frame;
  for i := 0 to High(FParams) do
    with FParams[i] do
    begin
      if NativeRef then
        Value := PPointer(Args^[NativeIndex(i)])^
      else
        Value := Args^[NativeIndex(i)];

      if LapeRef then
      begin
        PPointer(p)^ := Value;
        Inc(p, SizeOf(Pointer));
      end
      else
      begin
        if ({$IFNDEF FPC}@{$ENDIF}Assign <> nil) then
        begin
          FillChar(p^, Size, 0);
          Assign(p, Value, nil);
        end
        else
          Move(Value^, p^, Size);
        Inc(p, Size);
      end;
    end;

  if FRes.Present then
    if (FRes.HiddenIndex >= 0) then
      PPointer(p)^ := PPointer(Args^[FRes.HiddenIndex])^
    else if ({$IFNDEF FPC}@{$ENDIF}FRes.ToFFI <> nil) then
    begin
      FillChar(Buffer, SizeOf(Buffer), 0);
      PPointer(p)^ := @Buffer;
    end
    else
    begin
      FillChar(Res^, FRes.Typ.PTyp^.size, 0);
      PPointer(p)^ := Res;
    end;

  Runner.RunFrame(CodePos, FFrameSize);

  if ({$IFNDEF FPC}@{$ENDIF}FRes.ToFFI <> nil) then
    FRes.ToFFI(Res, @Buffer, nil);
end;

procedure ClosureBinder(var Cif: TFFICif; Res: Pointer; Args: PPointerArray; UserData: Pointer); cdecl;
begin
  TLapeFFIClosure(UserData).Invoke(Res, Args);
end;

procedure TLapeFFIClosure.Prepare(var Cif: TFFICif);
begin
  if (ffi_prep_closure_loc(FClosure^, Cif, @ClosureBinder, Self, FFunc) <> FFI_OK) then
    LapeException(lpeCannotPrepare);
end;

// Takes over the reference to ASignature.
constructor TLapeFFIClosure.Create(ASignature: TLapeFFISignature);
begin
  Assert(ASignature <> nil);
  inherited Create();

  FSignature := ASignature;
  FClosure := ffi_closure_alloc(SizeOf(TFFIClosure), FFunc);
  if (FClosure = nil) then
    LapeException(lpeCannotPrepare);
end;

destructor TLapeFFIClosure.Destroy;
begin
  if (FClosure <> nil) then
    ffi_closure_free(FClosure);
  if (FSignature <> nil) then
    FSignature.Release();

  inherited;
end;

var
  // How Lape calls imported methods: (Params: PParamArray) or (Params: PParamArray; Result: Pointer).
  LapeCif: array[Boolean] of TFFICif;
  LapeCifArgs: array[0..1] of PFFIType;
  LapeCifPrepared: Boolean;

procedure PrepareLapeCif;
begin
  if LapeCifPrepared then
    Exit;

  LapeCifArgs[0] := @ffi_type_pointer;
  LapeCifArgs[1] := @ffi_type_pointer;
  if (ffi_prep_cif(LapeCif[False], FFI_LAPE_ABI, 1, @ffi_type_void, @LapeCifArgs[0]) <> FFI_OK) or
     (ffi_prep_cif(LapeCif[True],  FFI_LAPE_ABI, 2, @ffi_type_void, @LapeCifArgs[0]) <> FFI_OK)
  then
    LapeException(lpeCannotPrepare);

  LapeCifPrepared := True;
end;

procedure TImportClosure.Invoke(Res: Pointer; Args: PPointerArray);
begin
  if FSignature.HasResult then
    FSignature.CallNative(FNativeFunc, PPointerArray(Args^[0]^), PPointer(Args^[1])^)
  else
    FSignature.CallNative(FNativeFunc, PPointerArray(Args^[0]^), nil);
end;

constructor TImportClosure.Create(ANativeFunc: Pointer; ASignature: TLapeFFISignature);
begin
  inherited Create(ASignature);
  FNativeFunc := ANativeFunc;

  PrepareLapeCif();
  Prepare(LapeCif[FSignature.HasResult]);
end;

constructor TImportClosure.CreateFrom(Template: TImportClosure; ANativeFunc: Pointer);
begin
  Create(ANativeFunc, Template.Signature.Ref());
end;

procedure TExportClosure.Invoke(Res: Pointer; Args: PPointerArray);
begin
  FSignature.CallLape(FRunner, FCodePos, Args, Res);
end;

constructor TExportClosure.Create(Emitter: TLapeCodeEmitter; ACodePos: TCodePos; ASignature: TLapeFFISignature);
begin
  inherited Create(ASignature);
  FSignature.CheckLapeCallable();

  FCodePos := ACodePos;
  FOwnsRunner := True;
  FRunner := TLapeCodeRunner.Create(Emitter);
  FRunner.DefFrameStackSize := 256 * 1024;
  FRunner.DefTryStackSize := 8;
  FRunner.DefCallStackSize := 8;

  Prepare(FSignature.FCif);
end;

// Shares the template's code runner, which must outlive this.
constructor TExportClosure.CreateFrom(Template: TExportClosure; ACodePos: TCodePos);
begin
  inherited Create(Template.Signature.Ref());

  FCodePos := ACodePos;
  FRunner := Template.FRunner;

  Prepare(FSignature.FCif);
end;

destructor TExportClosure.Destroy;
begin
  if FOwnsRunner then
    FRunner.Free();
  inherited;
end;

function LapeImportWrapper(Func: Pointer; Header: TLapeType_Method; ABI: TFFIABI = FFI_DEFAULT_ABI): TImportClosure;
begin
  try
    Result := TImportClosure.Create(Func, TLapeFFISignature.Create(Header, ABI));
  except
    Result := nil;
  end;
end;

function LapeImportWrapper(Func: Pointer; Compiler: TLapeCompiler; Header: lpString; ABI: TFFIABI = FFI_DEFAULT_ABI): TImportClosure;
begin
  Result := LapeImportWrapper(Func, _ParseMethodHeader(Compiler, Header), ABI);
end;

function LapeExportWrapper(Emitter: TLapeCodeEmitter; Func: TCodePos; Header: TLapeType_Method; ABI: TFFIABI = FFI_DEFAULT_ABI): TExportClosure;
begin
  try
    Result := TExportClosure.Create(Emitter, Func, TLapeFFISignature.Create(Header, ABI));
  except
    Result := nil;
  end;
end;

function LapeExportWrapper(Func: TLapeGlobalVar; ABI: TFFIABI = FFI_DEFAULT_ABI): TExportClosure;
begin
  if (Func = nil) or (not Func.HasType()) or (Func.VarType.Size < SizeOf(Pointer)) or
     (Func.VarType.Compiler = nil) or (Func.VarType.Compiler.Emitter = nil) or
     (PCodePos(Func.Ptr)^ = 0)
  then
    Exit(nil);

  Result := LapeExportWrapper(Func.VarType.Compiler.Emitter, PCodePos(Func.Ptr)^, Func.VarType as TLapeType_Method, ABI);
end;

end.

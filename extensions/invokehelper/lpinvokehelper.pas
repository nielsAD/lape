{
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  Calling a script method from the host, without FFI.
}
unit lpinvokehelper;

{$I lape.inc}

interface

uses
  SysUtils,
  lptypes, lpvartypes, lpinterpreter;

type
  TLapeInvokeHelper = class
  protected
    FCompiler: TLapeCompilerBase;
    FRunner: TLapeCodeRunner;
    FMethod: TLapeGlobalVar;
    FHeader: TLapeType_Method;
    FResult: TLapeGlobalVar;
    FArgs: TByteArray;
    FOffsets: array of Integer;
    FParams: array of Pointer;
    FParamCount: Integer;

    function ByValue(Index: Integer): Boolean;
    procedure AssignParam(Index: Integer; Dest, Src: Pointer);
  public
    constructor Create(Compiler: TLapeCompilerBase); reintroduce;
    destructor Destroy; override;

    // A method by name, or 'Type.Method' for a method of a type.
    procedure setMethod(Name: lpString); overload;
    procedure setMethod(Method: TLapeGlobalVar); overload;

    // Clears Self and the params.
    procedure Reset;
    procedure addSelf(Value: Pointer);
    // A pointer to the param's value, read when called.
    procedure addParam(Value: Pointer);
    // Returns the result, valid until the next call. nil for a procedure.
    function Call: Pointer;

    property Method: TLapeGlobalVar read FMethod;
    property Header: TLapeType_Method read FHeader;
  end;

implementation

uses
  lpmessages;

function TLapeInvokeHelper.ByValue(Index: Integer): Boolean;
begin
  with FHeader.Params[Index] do
    Result := (VarType <> nil) and (not (ParType in Lape_RefParams));
end;

procedure TLapeInvokeHelper.AssignParam(Index: Integer; Dest, Src: Pointer);
var
  DestVar, SrcVar: TLapeGlobalVar;
begin
  DestVar := FHeader.Params[Index].VarType.NewGlobalVarP(Dest);
  SrcVar := FHeader.Params[Index].VarType.NewGlobalVarP(Src);
  try
    DestVar.Writeable := True;
    DestVar.VarType.EvalConst(op_Assign, DestVar, SrcVar);
  finally
    DestVar.Free();
    SrcVar.Free();
  end;
end;

constructor TLapeInvokeHelper.Create(Compiler: TLapeCompilerBase);
begin
  inherited Create();
  Assert(Compiler <> nil);

  FCompiler := Compiler;
  FRunner := TLapeCodeRunner.Create(FCompiler.Emitter);
end;

destructor TLapeInvokeHelper.Destroy;
begin
  FResult.Free();
  FRunner.Free();

  inherited;
end;

procedure TLapeInvokeHelper.setMethod(Name: lpString);
var
  Decl: TLapeDeclaration;
  Typ: TLapeType;
  i: Integer;
begin
  i := Pos('.', Name);
  if (i > 0) then
  begin
    Typ := FCompiler.getGlobalType(Copy(Name, 1, i - 1));
    if (Typ = nil) or (not Typ.ManagedDeclarations.Get(Copy(Name, i + 1, MaxInt), Decl, bFalse)) then
      Decl := nil;
  end else
    Decl := FCompiler[Name];

  if (Decl is TLapeGlobalVar) and (TLapeGlobalVar(Decl).VarType is TLapeType_OverloadedMethod) then
    with TLapeGlobalVar(Decl).VarType.ManagedDeclarations do
      if (Count = 1) then
        Decl := Items[0]
      else
        LapeExceptionFmt('Method "%s" is overloaded, pass the overload to setMethod', [Name]);

  if (not (Decl is TLapeGlobalVar)) then
    LapeExceptionFmt(lpeUnknownDeclaration, [Name]);

  setMethod(TLapeGlobalVar(Decl));
end;

procedure TLapeInvokeHelper.setMethod(Method: TLapeGlobalVar);
var
  Offset, i: Integer;
begin
  if (Method = nil) or (not (Method.VarType is TLapeType_Method)) or (Method.VarType.BaseType <> ltScriptMethod) then
    LapeException(lpeScriptMethodExpected);

  reset();
  FreeAndNil(FResult);

  FMethod := Method;
  FHeader := TLapeType_Method(Method.VarType);
  if (FHeader.Res <> nil) then
    FResult := FHeader.Res.NewGlobalVarP();

  FArgs := nil;
  SetLength(FArgs, FHeader.ParamSize);
  SetLength(FOffsets, FHeader.Params.Count);
  SetLength(FParams, FHeader.Params.Count);

  Offset := 0;
  if (FHeader is TLapeType_MethodOfObject) then
    Inc(Offset, SizeOf(Pointer));
  for i := 0 to FHeader.Params.Count - 1 do
  begin
    FOffsets[i] := Offset;
    if ByValue(i) then
      Inc(Offset, FHeader.Params[i].VarType.Size)
    else
      Inc(Offset, SizeOf(Pointer));
  end;
  if (FHeader.Res <> nil) then
    Inc(Offset, SizeOf(Pointer));

  Assert(Offset = FHeader.ParamSize);
end;

procedure TLapeInvokeHelper.Reset;
begin
  if (Length(FArgs) > 0) then
    FillChar(FArgs[0], Length(FArgs), 0);
  FParamCount := 0;
end;

procedure TLapeInvokeHelper.addSelf(Value: Pointer);
begin
  if (not (FHeader is TLapeType_MethodOfObject)) then
    LapeExceptionFmt(lpeExpected, ['Method of a type']);
  Assert(Value <> nil);

  PPointer(@FArgs[0])^ := Value;
end;

procedure TLapeInvokeHelper.addParam(Value: Pointer);
begin
  if (FHeader = nil) then
    LapeException(lpeScriptMethodExpected);
  if (FParamCount >= FHeader.Params.Count) then
    LapeException(lpeTooMuchParameters);
  Assert(Value <> nil);

  FParams[FParamCount] := Value;
  Inc(FParamCount);
end;

function TLapeInvokeHelper.Call: Pointer;
var
  Frame: PByte;
  i: Integer;
begin
  if (FHeader = nil) then
    LapeException(lpeScriptMethodExpected);
  if (FHeader is TLapeType_MethodOfObject) and (PPointer(@FArgs[0])^ = nil) then
    LapeExceptionFmt(lpeExpected, ['Self']);
  if (FParamCount <> FHeader.Params.Count) then
    LapeExceptionFmt(lpeWrongNumberParams, [FHeader.Params.Count]);

  Result := nil;
  if (FResult <> nil) then
  begin
    FResult.VarType.FinalizeConst(FResult);
    FillChar(FResult.Ptr^, FResult.Size, 0);
    PPointer(@FArgs[Length(FArgs) - SizeOf(Pointer)])^ := FResult.Ptr;
    Result := FResult.Ptr;
  end;

  if (Length(FArgs) > 0) then
  begin
    Frame := FRunner.Write(FArgs[0], Length(FArgs));

    for i := 0 to FHeader.Params.Count - 1 do
      if ByValue(i) then
        AssignParam(i, @Frame[FOffsets[i]], FParams[i])
      else
        PPointer(@Frame[FOffsets[i]])^ := FParams[i];
  end;

  FRunner.Run(PCodePos(FMethod.Ptr)^);
end;

end.

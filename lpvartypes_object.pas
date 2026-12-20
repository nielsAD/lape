{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)
}
unit lpvartypes_object;

{$I lape.inc}

interface

uses
  Classes, SysUtils,
  lptypes, lpvartypes, lpvartypes_array, lpvartypes_record;

type
  TLapeType_Object = class(TLapeType_DynArray)
  protected
    FRecord: TLapeType_Record;

    function getAsString: lpString; override;
  public
    constructor Create(ACompiler: TLapeCompilerBase; ARecord: TLapeType_Record = nil; AName: lpString = ''); reintroduce;
    function CreateCopy(DeepCopy: Boolean = False): TLapeType; override;

    procedure ClearCache; override;
    function VarToStringBody(ToStr: TLapeType_OverloadedMethod = nil): lpString; override;

    procedure addField(FieldType: TLapeType; AName: lpString); virtual;
    procedure addConstField(FieldType: TLapeType; FieldValue: TLapeGlobalVar; AName: lpString); virtual;

    function HasChild(AName: lpString): Boolean; override;
    function HasConstantChild(Left: TLapeGlobalVar; AName: lpString): Boolean; override;
    function EvalRes(Op: EOperator; Right: TLapeGlobalVar; Flags: ELapeEvalFlags = []): TLapeType; override;
    function Eval(Op: EOperator; Left, Right: TResVar; Flags: ELapeEvalFlags; const Pos: TDocPos): TResVar; override;
    function EvalConst(Op: EOperator; ALeft, ARight: TLapeGlobalVar; Flags: ELapeEvalFlags): TLapeGlobalVar; override;

    procedure addArrayHelpers; override;

    property FieldRecord: TLapeType_Record read FRecord;
  end;

  function hasObject(Typ: TLapeType): Boolean;

implementation

uses
  lpmessages;

function hasObject(Typ: TLapeType): Boolean;

  function Check(Typ: TLapeType): Boolean;
  var
    i: Integer;
  begin
    if (Typ is TLapeType_Object) then
      Exit(True);

    if (Typ is TLapeType_Record) then
      for i := 0 to TLapeType_Record(Typ).FieldMap.Count - 1 do
        if Check(TLapeType_Record(Typ).FieldMap.ItemsI[i].FieldType) then
          Exit(True);

    if (Typ is TLapeType_DynArray) then
      if Check(TLapeType_DynArray(Typ).PType) then
        Exit(True);
    Result := False;
  end;

begin
  Result := Check(Typ);
end;

function TLapeType_Object.getAsString: lpString;
var
  i: Integer;
begin
  if (FAsString = '') then
  begin
    FAsString := 'object ';
    with FRecord do
      for i := 0 to FieldMap.Count - 1 do
        FAsString := FAsString + '[' + lpString(IntToStr(FieldMap.ItemsI[i].Offset)) + ']' + FieldMap.Key[i] + ': ' + FieldMap.ItemsI[i].FieldType.AsString + '; ';
    FAsString := FAsString + 'end';
  end;
  Result := inherited;
end;

constructor TLapeType_Object.Create(ACompiler: TLapeCompilerBase; ARecord: TLapeType_Record; AName: lpString);
begin
  inherited Create(ACompiler.getBaseType(ltUInt8), ACompiler, AName);

  if (ARecord = nil) then
    ARecord := TLapeType_Record(ACompiler.addManagedType(TLapeType_Record.Create(ACompiler, nil)));
  FRecord := ARecord;
end;

procedure TLapeType_Object.ClearCache;
begin
  FAsString := '';
end;

function TLapeType_Object.VarToStringBody(ToStr: TLapeType_OverloadedMethod): lpString;
var
  i: Integer;
begin
  Result :=
    'begin' +
    '  if (Param0 = nil) then' +
    '    Exit("nil");' +
    '  Result := '#39'{'#39;

  for i := 0 to FRecord.FieldMap.Count - 1 do
    with FRecord.FieldMap.ItemsI[i] do
    begin
      if (i > 0) then
        Result := Result + ' + ' + #39', '#39;
      if (ToStr <> nil) and (ToStr.getMethod(getTypeArray([FieldType])) <> nil) then
        Result := Result + ' + '#39 + FRecord.FieldMap.Key[i] + ' = '#39' + System.ToString(Param0.' + FRecord.FieldMap.Key[i] + ')';
    end;

  Result := Result + ' + '#39'}'#39'; end;';
end;

function TLapeType_Object.CreateCopy(DeepCopy: Boolean): TLapeType;
type
  TLapeClassType = class of TLapeType_Object;
begin
  if DeepCopy then
    Result := TLapeClassType(Self.ClassType).Create(FCompiler, TLapeType_Record(FCompiler.addManagedType(FRecord.CreateCopy(True))), Name)
  else
    Result := TLapeClassType(Self.ClassType).Create(FCompiler, FRecord, Name);

  with TLapeType_Object(Result) do
  begin
    inheritManagedDecls(Self, not DeepCopy);
    TypeID := Self.TypeID;
    CopyHints(Self);
  end;
end;

procedure TLapeType_Object.addField(FieldType: TLapeType; AName: lpString);
begin
  FRecord.addField(FieldType, AName);
end;

procedure TLapeType_Object.addConstField(FieldType: TLapeType; FieldValue: TLapeGlobalVar; AName: lpString);
var
  Field: TLapeGlobalVar;
begin
  Assert(FCompiler <> nil);

  Field := TLapeGlobalVar.Create(FieldType);
  Field.Name := AName;
  if (FieldValue <> nil) then
    FieldType.EvalConst(op_Assign, Field, FieldValue, [lefAssigning]);
  Field.isConstant := True;

  addSubDeclaration(Field);
end;

function TLapeType_Object.HasChild(AName: lpString): Boolean;
begin
  Result := FRecord.FieldMap.ExistsKey(AName) or HasSubDeclaration(AName, bTrue);
end;

function TLapeType_Object.EvalRes(Op: EOperator; Right: TLapeGlobalVar; Flags: ELapeEvalFlags): TLapeType;
begin
  if (Op = op_Dot) and ValidFieldName(Right) and FRecord.FieldMap.ExistsKey(PlpString(Right.Ptr)^) then
    Result := FRecord.FieldMap[PlpString(Right.Ptr)^].FieldType
  else
    Result := inherited;
end;

function TLapeType_Object.Eval(Op: EOperator; Left, Right: TResVar; Flags: ELapeEvalFlags; const Pos: TDocPos): TResVar;
begin
  if (Op = op_Dot) and ValidFieldName(Right) and FRecord.FieldMap.ExistsKey(PlpString(Right.VarPos.GlobalVar.Ptr)^) then
  begin
    Assert(FCompiler <> nil);
    Assert(Left.VarType = Self);

    Left.VarType := FCompiler.getPointerType(FRecord, False);
    Result := Left.VarType.Eval(op_Deref, Left, NullResVar, [], Pos);
    Result := FRecord.Eval(op_Dot, Result, Right, Flags, Pos);
    Result.CopyFlags(Left);
  end else
    Result := inherited;
end;

function TLapeType_Object.HasConstantChild(Left: TLapeGlobalVar; AName: lpString): Boolean;
begin
  if FRecord.FieldMap.ExistsKey(AName) then
    Result := False
  else
    Result := inherited HasConstantChild(Left, AName);
end;

function TLapeType_Object.EvalConst(Op: EOperator; ALeft, ARight: TLapeGlobalVar; Flags: ELapeEvalFlags): TLapeGlobalVar;
begin
  if (Op = op_Dot) and (ALeft <> nil) and ValidFieldName(ARight) and FRecord.FieldMap.ExistsKey(PlpString(ARight.Ptr)^) then
  begin
    with FRecord.FieldMap[PlpString(ARight.Ptr)^] do
    begin
      Result := FieldType.NewGlobalVarP(Pointer(PtrUInt(ALeft.Ptr) + Offset));
      Result.CopyFlags(ALeft);
    end
  end else
    Result := inherited;
end;

procedure TLapeType_Object.addArrayHelpers;
begin
  { nothing }
end;


end.


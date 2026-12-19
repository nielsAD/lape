{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Bytecode emitter.
}
unit lpcodeemitter;

{$I lape.inc}

interface

uses
  Classes, SysUtils,
  lptypes, lpinterpreter_types, lptokenizer;

type
  PLapeEvalProc = ^TLapeEvalProc;

  TLapeCodeEmitterBase = class(TLapeBaseClass)
  protected
  type
    // A code position stored outside the code (a method's start), and the method's name, for stack traces.
    TCodePointer = record
      Ptr: PCodePos;
      Name: lpString;
    end;

    TCodeDocPos = record
      CodeOffset: Integer;
      DocPos: TDocPos;
    end;
  protected
    FCode: TCodeArray;
    FCodePtr: PByte;
    FCodeCur: Integer;
    FCodePointers: array of TCodePointer;
    FCodePointerCount: Integer;
    // Each instruction's script position is kept beside the code, not in it: FCodeDocPos has an entry per instruction,
    // sorted by code offset.
    FCodeDocPos: array of TCodeDocPos;
    FCodeDocPosCount: Integer;

    procedure _Int8(v: Int8; Pos: PInt8); virtual;
    procedure _UInt8(v: UInt8; Pos: PUInt8); virtual;
    procedure _Int16(v: Int16; Pos: PInt16); virtual;
    procedure _UInt16(v: UInt16; Pos: PUInt16); virtual;
    procedure _Int32(v: Int32; Pos: PInt32); virtual;
    procedure _UInt32(v: UInt32; Pos: PUInt32); virtual;
    procedure _Int64(v: Int64; Pos: PInt64); virtual;
    procedure _UInt64(v: UInt64; Pos: PUInt64); virtual;
    procedure _Pointer(v: Pointer; Pos: PPointer); virtual;

    procedure _Opcode(v: opCode; Pos: opCodeP); virtual;
    procedure _CodePos(v: TCodePos; Pos: PCodePos); virtual;
    procedure _CodeOffset(v: TCodeOffset; Pos: PCodeOffset); virtual;

    procedure _EvalProc(v: TLapeEvalProc; Pos: PLapeEvalProc); virtual;
    procedure _StackOffset(v: TStackOffset; Pos: PStackOffset); virtual;
    procedure _FrameOffset(v: TFrameOffset; Pos: PFrameOffset); virtual;
    procedure _PointerOffset(v: TPointerOffset; Pos: PPointerOffset); virtual;
    procedure _ParamSize(v: TParamSize; Pos: PParamSize); virtual;

    function findCodeDocPos(CodeOffset: Integer; out Index: Integer): Boolean;
    procedure setCodeDocPos(CodeOffset: Integer; const Pos: TDocPos);
    function GetCodePointerName(CodePos: TCodePos): lpString;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure Reset; virtual;

    function addCodePointer(p: PCodePos; Name: lpString = ''): Integer; virtual;

    procedure EnsureCodeGrowth(Len: Integer); virtual;




    // The script position of the instruction that starts at CodeOffset, or nil. It points into the table, so it's valid
    // until code is next emitted or deleted.
    function DocPosAt(CodeOffset: Integer): PDocPos;

    // Fill in a forward jump, try or frame size emitted before its target was known.
    procedure PatchJmp(At, Target: Integer);
    procedure PatchTry(At: Integer; AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset);
    procedure PatchFrameSize(At: Integer; ASize: TStackOffset);

    function _op(op: opCode; Size: Word; const Pos: TDocPos): Integer;
    function _VarOperand(op: opCode; AVar: TFrameOffset; const Pos: TDocPos): Integer;

    function _InterpreterCall(Op: opCode; AResult, AParam: TFrameOffset; const Pos: TDocPos): Integer;
    function _ReRaiseException(const Pos: TDocPos): Integer;
    function _Frame(ASize: TStackOffset; const Pos: TDocPos): Integer;
    function _JmpVar(ATarget: TFrameOffset; const Pos: TDocPos): Integer;
    function _Halt(const Pos: TDocPos): Integer;
    function _JmpSafeR(Jmp: TCodeOffset; const Pos: TDocPos): Integer;

    function _EnterTry(AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset; const Pos: TDocPos): Integer;
    function _EndExcept(const Pos: TDocPos): Integer;
    function _EndTry(const Pos: TDocPos): Integer;

    function _Return(const Pos: TDocPos): Integer;

    function _CallScript_Var(AVOffset: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallScript_PVar(AVOffset: TFrameOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallScript_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Var(AVOffset: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_PVar(AVOffset: TFrameOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Var_Var(AVOffsetS: TFrameOffset; AVOffsetD: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Var_PVar(AVOffsetS: TFrameOffset; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Var_Ptr(AVOffsetS: TFrameOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_PVar_Var(AVOffsetS: TFrameOffset; APOffsetS: TPointerOffset; AVOffsetD: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_PVar_PVar(AVOffsetS: TFrameOffset; APOffsetS: TPointerOffset; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_PVar_Ptr(AVOffsetS: TFrameOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _CallImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;

    function _JmpR(Jmp: TCodeOffset; const Pos: TDocPos): Integer;

    function _JmpR_Var(op: opCode; Jmp: TCodeOffset; AVOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _JmpR_Ptr(op: opCode; Jmp: TCodeOffset; APtr: Pointer; const Pos: TDocPos): Integer;
    function _JmpR_PVar(op: opCode; Jmp: TCodeOffset; AVOffset: TFrameOffset; APOffset: TPointerOffset; const Pos: TDocPos): Integer;

    //jump relative if
    function _JmpRIf_Var(Jmp: TCodeOffset; VOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; const Pos: TDocPos): Integer;
    function _JmpRIf_PVar(Jmp: TCodeOffset; VOffset: TFrameOffset; POffset: TPointerOffset; const Pos: TDocPos): Integer;
    //jump relative if not
    function _JmpRIfNot_Var(Jmp: TCodeOffset; VOffset: TFrameOffset; const Pos: TDocPos): Integer;
    function _JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; const Pos: TDocPos): Integer;
    function _JmpRIfNot_PVar(Jmp: TCodeOffset; VOffset: TFrameOffset; POffset: TPointerOffset; const Pos: TDocPos): Integer;


    function _Eval_PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APtrL, APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; APtrL, APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
    function _Eval_PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
    function _Eval_PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
    function _Eval_PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;

    property Code: PByte read FCodePtr;
    property CodeLen: Integer read FCodeCur;

    property CodePointerName[Pos: TCodePos]: lpString read GetCodePointerName;
  end;

implementation

uses
  lpmessages;

procedure TLapeCodeEmitterBase._Int8(v: Int8; Pos: PInt8);          begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt8(v: UInt8; Pos: PUInt8);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Int16(v: Int16; Pos: PInt16);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt16(v: UInt16; Pos: PUInt16);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Int32(v: Int32; Pos: PInt32);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt32(v: UInt32; Pos: PUInt32);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Int64(v: Int64; Pos: PInt64);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt64(v: UInt64; Pos: PUInt64);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Pointer(v: Pointer; Pos: PPointer); begin Pos^ := v; end;

procedure TLapeCodeEmitterBase._Opcode(v: opCode; Pos: opCodeP);              begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._CodePos(v: TCodePos; Pos: PCodePos);          begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._CodeOffset(v: TCodeOffset; Pos: PCodeOffset); begin Pos^ := v; end;

procedure TLapeCodeEmitterBase._EvalProc(v: TLapeEvalProc; Pos: PLapeEvalProc);           begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._FrameOffset(v: TFrameOffset; Pos: PFrameOffset); begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._PointerOffset(v: TPointerOffset; Pos: PPointerOffset);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._StackOffset(v: TStackOffset; Pos: PStackOffset);          begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._ParamSize(v: TParamSize; Pos: PParamSize);                begin Pos^ := v; end;

function TLapeCodeEmitterBase.findCodeDocPos(CodeOffset: Integer; out Index: Integer): Boolean;
var
  Lo, Hi, Mid: Integer;
begin
  Lo := 0;
  Hi := FCodeDocPosCount - 1;
  while (Lo <= Hi) do
  begin
    Mid := (Lo + Hi) div 2;
    if (FCodeDocPos[Mid].CodeOffset = CodeOffset) then
    begin
      Index := Mid;
      Exit(True);
    end;

    if (FCodeDocPos[Mid].CodeOffset < CodeOffset) then
      Lo := Mid + 1
    else
      Hi := Mid - 1;
  end;

  Index := Lo;
  Result := False;
end;

procedure TLapeCodeEmitterBase.setCodeDocPos(CodeOffset: Integer; const Pos: TDocPos);
begin
  if (FCodeDocPosCount = Length(FCodeDocPos)) then
    SetLength(FCodeDocPos, 2 * FCodeDocPosCount + 1024);
  FCodeDocPos[FCodeDocPosCount].CodeOffset := CodeOffset;
  FCodeDocPos[FCodeDocPosCount].DocPos := Pos;
  Inc(FCodeDocPosCount);
end;

function TLapeCodeEmitterBase.DocPosAt(CodeOffset: Integer): PDocPos;
var
  Index: Integer;
begin
  if findCodeDocPos(CodeOffset, Index) then
    Result := @FCodeDocPos[Index].DocPos
  else
    Result := nil;
end;

function TLapeCodeEmitterBase.GetCodePointerName(CodePos: TCodePos): lpString;
var
  i: Integer;
begin
  for i := 0 to FCodePointerCount - 1 do
    if (FCodePointers[i].Ptr^ = CodePos) then
    begin
      Result := FCodePointers[i].Name;
      Exit;
    end;

  Result := '';
end;

constructor TLapeCodeEmitterBase.Create;
begin
  inherited;

  Reset();
end;

destructor TLapeCodeEmitterBase.Destroy;
begin
  Reset();

  inherited;
end;

procedure TLapeCodeEmitterBase.Reset;
begin
  FCodeCur := 0;
  FCodePointers := nil;
  FCodePointerCount := 0;
  FCodeDocPos := nil;
  FCodeDocPosCount := 0;
  
  EnsureCodeGrowth(0);
end;

function TLapeCodeEmitterBase.addCodePointer(p: PCodePos; Name: lpString): Integer;
begin
  if (p = nil) then
    Exit(-1);

  if (FCodePointerCount = Length(FCodePointers)) then
    SetLength(FCodePointers, 2 * FCodePointerCount + 64);
  FCodePointers[FCodePointerCount].Ptr := p;
  FCodePointers[FCodePointerCount].Name := Name;
  Result := FCodePointerCount;
  Inc(FCodePointerCount);
end;

procedure TLapeCodeEmitterBase.EnsureCodeGrowth(Len: Integer);
begin
  if (FCodeCur + Len >= Length(FCode)) then
  begin
    if (Length(FCode) = 0) then
      SetLength(FCode, 32768)
    else
      SetLength(FCode, Length(FCode) * 2);

    FCodePtr := @FCode[0];
  end;
end;

procedure TLapeCodeEmitterBase.PatchJmp(At, Target: Integer);
begin
  POC_JmpR(@FCode[At])^.Offset := Target - At;
end;

procedure TLapeCodeEmitterBase.PatchTry(At: Integer; AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset);
begin
  with POC_EnterTry(@FCode[At])^ do
  begin
    JmpExcept := AJmpExcept;
    JmpFinally := AJmpFinally;
    JmpEnd := AJmpEnd;
  end;
end;

procedure TLapeCodeEmitterBase.PatchFrameSize(At: Integer; ASize: TStackOffset);
begin
  POC_Frame(@FCode[At])^.Size := ASize;
end;

function TLapeCodeEmitterBase._op(op: opCode; Size: Word; const Pos: TDocPos): Integer;
begin
  EnsureCodeGrowth(Size);
  Result := FCodeCur;
  Inc(FCodeCur, Size);
  _Opcode(op, @FCode[Result]);
  setCodeDocPos(Result, Pos);
end;

function TLapeCodeEmitterBase._VarOperand(op: opCode; AVar: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_VarOperand), Pos);
  with POC_VarOperand(@FCode[Result])^ do
    _FrameOffset(AVar, @VOffset);
end;

function TLapeCodeEmitterBase._InterpreterCall(Op: opCode; AResult, AParam: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Assert(Op in [ocExceptionMessage..ocCallStack]);
  Result := _op(Op, SizeOf(TOC_InterpreterCall), Pos);
  with POC_InterpreterCall(@FCode[Result])^ do
  begin
    _FrameOffset(AResult, @VOffsetD);
    _FrameOffset(AParam, @VOffsetS);
  end;
end;


function TLapeCodeEmitterBase._ReRaiseException(const Pos: TDocPos): Integer;
begin
  Result := _op(ocReRaiseException, SizeOf(TOC_None), Pos);
end;

function TLapeCodeEmitterBase._Frame(ASize: TStackOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocFrame, SizeOf(TOC_Frame), Pos);
  POC_Frame(@FCode[Result])^.Size := ASize;
end;

function TLapeCodeEmitterBase._JmpVar(ATarget: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _VarOperand(ocJmpVar, ATarget, Pos);
end;

function TLapeCodeEmitterBase._Halt(const Pos: TDocPos): Integer;
begin
  Result := _op(ocHalt, SizeOf(TOC_None), Pos);
end;

function TLapeCodeEmitterBase._JmpSafeR(Jmp: TCodeOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocJmpSafeR, SizeOf(TOC_JmpR), Pos);
  POC_JmpR(@FCode[Result])^.Offset := Jmp;
end;

function TLapeCodeEmitterBase._EnterTry(AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEnterTry, SizeOf(TOC_EnterTry), Pos);
  with POC_EnterTry(@FCode[Result])^ do
  begin
    _CodeOffset(AJmpExcept, @JmpExcept);
    _CodeOffset(AJmpFinally, @JmpFinally);
    _CodeOffset(AJmpEnd, @JmpEnd);
  end;
end;

function TLapeCodeEmitterBase._EndExcept(const Pos: TDocPos): Integer;
begin
  Result := _op(ocEndExcept, SizeOf(TOC_None), Pos);
end;

function TLapeCodeEmitterBase._EndTry(const Pos: TDocPos): Integer;
begin
  Result := _op(ocEndTry, SizeOf(TOC_None), Pos);
end;

function TLapeCodeEmitterBase._Return(const Pos: TDocPos): Integer;
begin
  Result := _op(ocReturn, SizeOf(TOC_None), Pos);
end;

{$I lpcodeemitter_instructions.inc}

end.


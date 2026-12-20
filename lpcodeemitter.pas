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
  TLapeCodeEmitterBase = class(TLapeBaseClass)
  protected
  type
    // Where a method starts and its name, for stack traces.
    TCodeName = record
      CodePos: Integer;
      Name: lpString;
    end;

    // The script position of the instructions from CodePos up to the next entry.
    TCodeDocPos = record
      CodePos: Integer;
      DocPos: TDocPos;
    end;
  protected
    FCode: TCodeArray;
    FCodePtr: PByte;
    FCodeCur: Integer;
    // Both are kept beside the code and sorted by code position. FCodeDocPos only gets an entry where the position
    // changes.
    FCodeNames: array of TCodeName;
    FCodeNameCount: Integer;
    FCodeDocPos: array of TCodeDocPos;
    FCodeDocPosCount: Integer;

    procedure EnsureCodeGrowth(Len: Integer); virtual;
  public
    constructor Create; override;
    destructor Destroy; override;
    procedure Reset; virtual;
    // Ends the code with ocNone, after everything else has been emitted.
    procedure Finish; virtual;

    // Name the method that starts at CodePos. Methods are added in code order.
    procedure addCodeName(CodePos: TCodePos; Name: lpString); virtual;
    // Give the instructions from CodePos the script position Pos. Positions are added in code order.
    procedure addCodeDocPos(CodePos: Integer; const Pos: TDocPos); virtual;

    // The script position of the instruction that starts at CodePos
    function DocPosAt(CodePos: Integer): PDocPos;
    // The name of the method that starts at CodePos, or ''.
    function NameAt(CodePos: TCodePos): lpString;

    // Fill in a forward jump, try or frame size emitted before its target was known.
    procedure PatchJmp(At, Target: Integer);
    procedure PatchTry(At: Integer; AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset);
    procedure PatchFrameSize(At: Integer; ASize: TStackOffset);
    procedure PatchFrameTry(At: Integer; AJmpFinally, AJmpEnd: TCodeOffset);

    function _op(op: opCode; Size: Word; const Pos: TDocPos): Integer;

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
    function _ReturnNoTry(const Pos: TDocPos): Integer;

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
  end;

implementation

uses
  lpmessages;

procedure TLapeCodeEmitterBase.addCodeDocPos(CodePos: Integer; const Pos: TDocPos);
begin
  if (FCodeDocPosCount > 0) then
    with FCodeDocPos[FCodeDocPosCount - 1].DocPos do
      if (Line = Pos.Line) and (Col = Pos.Col) and (FileName = Pos.FileName) then
        Exit;

  if (FCodeDocPosCount = Length(FCodeDocPos)) then
    SetLength(FCodeDocPos, 2 * FCodeDocPosCount + 1024);
  FCodeDocPos[FCodeDocPosCount].CodePos := CodePos;
  FCodeDocPos[FCodeDocPosCount].DocPos := Pos;
  Inc(FCodeDocPosCount);
end;

function TLapeCodeEmitterBase.DocPosAt(CodePos: Integer): PDocPos;
var
  Lo, Hi, Mid: Integer;
begin
  // The last entry at or before CodePos.
  Result := nil;
  Lo := 0;
  Hi := FCodeDocPosCount - 1;
  while (Lo <= Hi) do
  begin
    Mid := (Lo + Hi) div 2;
    if (FCodeDocPos[Mid].CodePos <= CodePos) then
    begin
      Result := @FCodeDocPos[Mid].DocPos;
      Lo := Mid + 1;
    end else
      Hi := Mid - 1;
  end;
end;

function TLapeCodeEmitterBase.NameAt(CodePos: TCodePos): lpString;
var
  Lo, Hi, Mid: Integer;
begin
  Lo := 0;
  Hi := FCodeNameCount - 1;
  while (Lo <= Hi) do
  begin
    Mid := (Lo + Hi) div 2;
    if (FCodeNames[Mid].CodePos = CodePos) then
      Exit(FCodeNames[Mid].Name);

    if (FCodeNames[Mid].CodePos < CodePos) then
      Lo := Mid + 1
    else
      Hi := Mid - 1;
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
  FCodeNames := nil;
  FCodeNameCount := 0;
  FCodeDocPos := nil;
  FCodeDocPosCount := 0;

  if (Length(FCode) = 0) then
    SetLength(FCode, 65536);
  FCodePtr := @FCode[0];
end;

procedure TLapeCodeEmitterBase.addCodeName(CodePos: TCodePos; Name: lpString);
begin
  Assert((FCodeNameCount = 0) or (FCodeNames[FCodeNameCount - 1].CodePos < CodePos));

  if (FCodeNameCount = Length(FCodeNames)) then
    SetLength(FCodeNames, 2 * FCodeNameCount + 64);
  FCodeNames[FCodeNameCount].CodePos := CodePos;
  FCodeNames[FCodeNameCount].Name := Name;
  Inc(FCodeNameCount);
end;

procedure TLapeCodeEmitterBase.EnsureCodeGrowth(Len: Integer);
begin
  if (FCodeCur + Len >= Length(FCode)) then
  begin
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

procedure TLapeCodeEmitterBase.PatchFrameTry(At: Integer; AJmpFinally, AJmpEnd: TCodeOffset);
begin
  with POC_Frame(@FCode[At])^ do
  begin
    JmpFinally := AJmpFinally;
    JmpEnd := AJmpEnd;
  end;
end;

function TLapeCodeEmitterBase._op(op: opCode; Size: Word; const Pos: TDocPos): Integer;
begin
  EnsureCodeGrowth(Size);
  Result := FCodeCur;
  Inc(FCodeCur, Size);
  POpCode(@FCode[Result])^ := op;
  addCodeDocPos(Result, Pos);
end;

function TLapeCodeEmitterBase._InterpreterCall(Op: opCode; AResult, AParam: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Assert(Op in [ocExceptionMessage..ocCallStack]);
  Result := _op(Op, SizeOf(TOC_InterpreterCall), Pos);
  with POC_InterpreterCall(@FCode[Result])^ do
  begin
    VOffsetD := AResult;
    VOffsetS := AParam;
  end;
end;


function TLapeCodeEmitterBase._ReRaiseException(const Pos: TDocPos): Integer;
begin
  Result := _op(ocReRaiseException, SizeOf(TOC_None), Pos);
end;

function TLapeCodeEmitterBase._Frame(ASize: TStackOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocFrame, SizeOf(TOC_Frame), Pos);
  with POC_Frame(@FCode[Result])^ do
  begin
    Size := ASize;
    JmpFinally := 0;
    JmpEnd := 0;
  end;
end;

function TLapeCodeEmitterBase._JmpVar(ATarget: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocJmpVar, SizeOf(TOC_JmpVar), Pos);
  POC_JmpVar(@FCode[Result])^.VOffset := ATarget;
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
    JmpExcept := AJmpExcept;
    JmpFinally := AJmpFinally;
    JmpEnd := AJmpEnd;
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

function TLapeCodeEmitterBase._ReturnNoTry(const Pos: TDocPos): Integer;
begin
  Result := _op(ocReturnNoTry, SizeOf(TOC_None), Pos);
end;

procedure TLapeCodeEmitterBase.Finish;
begin
  _op(ocNone, SizeOf(TOC_None), NullDocPos);
end;

{$I lpcodeemitter_instructions.inc}

end.


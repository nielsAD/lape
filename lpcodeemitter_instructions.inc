{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  The emitter's functions for the calls, jumps and evals: one per instruction.
}
{%MainUnit lpcodeemitter.pas}

function TLapeCodeEmitterBase._CallScript_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallScript_Var, SizeOf(TOC_Call_Var), Offset, Pos);
  with POC_Call_Var(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffset, @VOffset);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallScript_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallScript_PVar, SizeOf(TOC_Call_PVar), Offset, Pos);
  with POC_Call_PVar(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffset, @VOffset);
    _PointerOffset(APOffset, @POffset);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallScript_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallScript_Ptr, SizeOf(TOC_Call_Ptr), Offset, Pos);
  with POC_Call_Ptr(@FCode[Result])^ do
  begin
    _Pointer(APtr, @Ptr);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _CallScript_Var(AVOffset, AParamSize, AAOffset, Offset, Pos);
  _Opcode(ocCallImported_Var, @FCode[Result]);
end;

function TLapeCodeEmitterBase._CallImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _CallScript_PVar(AVOffset, APOffset, AParamSize, AAOffset, Offset, Pos);
  _Opcode(ocCallImported_PVar, @FCode[Result]);
end;

function TLapeCodeEmitterBase._CallImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _CallScript_Ptr(APtr, AParamSize, AAOffset, Offset, Pos);
  _Opcode(ocCallImported_Ptr, @FCode[Result]);
end;

function TLapeCodeEmitterBase._CallImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_Var_Var, SizeOf(TOC_Call_Var_Var), Offset, Pos);
  with POC_Call_Var_Var(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_Var_PVar, SizeOf(TOC_Call_Var_PVar), Offset, Pos);
  with POC_Call_Var_PVar(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_Var_Ptr, SizeOf(TOC_Call_Var_Ptr), Offset, Pos);
  with POC_Call_Var_Ptr(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_PVar_Var, SizeOf(TOC_Call_PVar_Var), Offset, Pos);
  with POC_Call_PVar_Var(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_PVar_PVar, SizeOf(TOC_Call_PVar_PVar), Offset, Pos);
  with POC_Call_PVar_PVar(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_PVar_Ptr, SizeOf(TOC_Call_PVar_Ptr), Offset, Pos);
  with POC_Call_PVar_Ptr(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_Ptr_Var, SizeOf(TOC_Call_Ptr_Var), Offset, Pos);
  with POC_Call_Ptr_Var(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_Ptr_PVar, SizeOf(TOC_Call_Ptr_PVar), Offset, Pos);
  with POC_Call_Ptr_PVar(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocCallImported_Ptr_Ptr, SizeOf(TOC_Call_Ptr_Ptr), Offset, Pos);
  with POC_Call_Ptr_Ptr(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallScript_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallScript_Var(AVOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallScript_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallScript_PVar(AVOffset, APOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallScript_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallScript_Ptr(APtr, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Var(AVOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_PVar(AVOffset, APOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Ptr(APtr, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Var_Var(AVOffsetS, AVOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Var_PVar(AVOffsetS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Var_Ptr(AVOffsetS, APtrD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_PVar_Var(AVOffsetS, APOffsetS, AVOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_PVar_PVar(AVOffsetS, APOffsetS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_PVar_Ptr(AVOffsetS, APOffsetS, APtrD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Ptr_Var(APtrS, AVOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Ptr_PVar(APtrS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._CallImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _CallImported_Ptr_Ptr(APtrS, APtrD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._JmpR(Jmp: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocJmpR, SizeOf(TOC_JmpR), Offset, Pos);
  POC_JmpR(@FCode[Result])^.Offset := Jmp;
end;

function TLapeCodeEmitterBase._JmpR_Var(op: opCode; Jmp: TCodeOffset; AVOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_Var), Offset, Pos);
  with POC_JmpR_Var(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _VarStackOffset(AVOffset, @VOffset);
  end;
end;

function TLapeCodeEmitterBase._JmpR_Ptr(op: opCode; Jmp: TCodeOffset; APtr: Pointer; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_Ptr), Offset, Pos);
  with POC_JmpR_Ptr(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _Pointer(APtr, @Ptr);
  end;
end;

function TLapeCodeEmitterBase._JmpR_PVar(op: opCode; Jmp: TCodeOffset; AVOffset: TVarStackOffset; APOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_PVar), Offset, Pos);
  with POC_JmpR_PVar(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _VarStackOffset(AVOffset, @VOffset);
    _PointerOffset(APOffset, @POffset);
  end;
end;

//jump relative if
function TLapeCodeEmitterBase._JmpRIf_Var(Jmp: TCodeOffset; VOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Var(ocJmpRIf_Var, Jmp, VOffset, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Ptr(ocJmpRIf_Ptr, Jmp, Ptr, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_PVar(Jmp: TCodeOffset; VOffset: TVarStackOffset; POffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_PVar(ocJmpRIf_PVar, Jmp, VOffset, POffset, Offset, Pos);
end;

//jump relative if not
function TLapeCodeEmitterBase._JmpRIfNot_Var(Jmp: TCodeOffset; VOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Var(ocJmpRIfNot_Var, Jmp, VOffset, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Ptr(ocJmpRIfNot_Ptr, Jmp, Ptr, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_PVar(Jmp: TCodeOffset; VOffset: TVarStackOffset; POffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_PVar(ocJmpRIfNot_PVar, Jmp, VOffset, POffset, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpR(Jmp: TCodeOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpR(Jmp, o, Pos);
end;

//jump relative if
function TLapeCodeEmitterBase._JmpRIf_Var(Jmp: TCodeOffset; VOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIf_Var(Jmp, VOffset, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIf_Ptr(Jmp, Ptr, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_PVar(Jmp: TCodeOffset; VOffset: TVarStackOffset; POffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIf_PVar(Jmp, VOffset, POffset, o, Pos);
end;

//jump relative if not
function TLapeCodeEmitterBase._JmpRIfNot_Var(Jmp: TCodeOffset; VOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIfNot_Var(Jmp, VOffset, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIfNot_Ptr(Jmp, Ptr, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_PVar(Jmp: TCodeOffset; VOffset: TVarStackOffset; POffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIfNot_PVar(Jmp, VOffset, POffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_PtrR, SizeOf(TOC_Eval_PtrD_PtrL_PtrR), Offset, Pos);
  with POC_Eval_PtrD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_PtrL_PtrR(AProc, APtrD, APtrL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_VarR, SizeOf(TOC_Eval_PtrD_PtrL_VarR), Offset, Pos);
  with POC_Eval_PtrD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_PtrL_VarR(AProc, APtrD, APtrL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_PVarR, SizeOf(TOC_Eval_PtrD_PtrL_PVarR), Offset, Pos);
  with POC_Eval_PtrD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_PtrL_PVarR(AProc, APtrD, APtrL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_PtrR, SizeOf(TOC_Eval_PtrD_VarL_PtrR), Offset, Pos);
  with POC_Eval_PtrD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_VarL_PtrR(AProc, APtrD, AVOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_VarR, SizeOf(TOC_Eval_PtrD_VarL_VarR), Offset, Pos);
  with POC_Eval_PtrD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_VarL_VarR(AProc, APtrD, AVOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_PVarR, SizeOf(TOC_Eval_PtrD_VarL_PVarR), Offset, Pos);
  with POC_Eval_PtrD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_VarL_PVarR(AProc, APtrD, AVOffsetL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_PtrR, SizeOf(TOC_Eval_PtrD_PVarL_PtrR), Offset, Pos);
  with POC_Eval_PtrD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_PVarL_PtrR(AProc, APtrD, AVOffsetL, APOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_VarR, SizeOf(TOC_Eval_PtrD_PVarL_VarR), Offset, Pos);
  with POC_Eval_PtrD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_PVarL_VarR(AProc, APtrD, AVOffsetL, APOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_PVarR, SizeOf(TOC_Eval_PtrD_PVarL_PVarR), Offset, Pos);
  with POC_Eval_PtrD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PtrD_PVarL_PVarR(AProc, APtrD, AVOffsetL, APOffsetL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_PtrR, SizeOf(TOC_Eval_VarD_PtrL_PtrR), Offset, Pos);
  with POC_Eval_VarD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_PtrL_PtrR(AProc, AVOffsetD, APtrL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_VarR, SizeOf(TOC_Eval_VarD_PtrL_VarR), Offset, Pos);
  with POC_Eval_VarD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_PtrL_VarR(AProc, AVOffsetD, APtrL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_PVarR, SizeOf(TOC_Eval_VarD_PtrL_PVarR), Offset, Pos);
  with POC_Eval_VarD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_PtrL_PVarR(AProc, AVOffsetD, APtrL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_VarL_PtrR, SizeOf(TOC_Eval_VarD_VarL_PtrR), Offset, Pos);
  with POC_Eval_VarD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_VarL_PtrR(AProc, AVOffsetD, AVOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_VarL_VarR, SizeOf(TOC_Eval_VarD_VarL_VarR), Offset, Pos);
  with POC_Eval_VarD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_VarL_VarR(AProc, AVOffsetD, AVOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_VarL_PVarR, SizeOf(TOC_Eval_VarD_VarL_PVarR), Offset, Pos);
  with POC_Eval_VarD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_VarL_PVarR(AProc, AVOffsetD, AVOffsetL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_PtrR, SizeOf(TOC_Eval_VarD_PVarL_PtrR), Offset, Pos);
  with POC_Eval_VarD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_PVarL_PtrR(AProc, AVOffsetD, AVOffsetL, APOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_VarR, SizeOf(TOC_Eval_VarD_PVarL_VarR), Offset, Pos);
  with POC_Eval_VarD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_PVarL_VarR(AProc, AVOffsetD, AVOffsetL, APOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_PVarR, SizeOf(TOC_Eval_VarD_PVarL_PVarR), Offset, Pos);
  with POC_Eval_VarD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_VarD_PVarL_PVarR(AProc, AVOffsetD, AVOffsetL, APOffsetL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_PtrR, SizeOf(TOC_Eval_PVarD_PtrL_PtrR), Offset, Pos);
  with POC_Eval_PVarD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_PtrL_PtrR(AProc, AVOffsetD, APOffsetD, APtrL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_VarR, SizeOf(TOC_Eval_PVarD_PtrL_VarR), Offset, Pos);
  with POC_Eval_PVarD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_PtrL_VarR(AProc, AVOffsetD, APOffsetD, APtrL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_PVarR, SizeOf(TOC_Eval_PVarD_PtrL_PVarR), Offset, Pos);
  with POC_Eval_PVarD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_PtrL_PVarR(AProc, AVOffsetD, APOffsetD, APtrL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_PtrR, SizeOf(TOC_Eval_PVarD_VarL_PtrR), Offset, Pos);
  with POC_Eval_PVarD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_VarL_PtrR(AProc, AVOffsetD, APOffsetD, AVOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_VarR, SizeOf(TOC_Eval_PVarD_VarL_VarR), Offset, Pos);
  with POC_Eval_PVarD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_VarL_VarR(AProc, AVOffsetD, APOffsetD, AVOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_PVarR, SizeOf(TOC_Eval_PVarD_VarL_PVarR), Offset, Pos);
  with POC_Eval_PVarD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_VarL_PVarR(AProc, AVOffsetD, APOffsetD, AVOffsetL, AVOffsetR, APOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_PtrR, SizeOf(TOC_Eval_PVarD_PVarL_PtrR), Offset, Pos);
  with POC_Eval_PVarD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_PVarL_PtrR(AProc, AVOffsetD, APOffsetD, AVOffsetL, APOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_VarR, SizeOf(TOC_Eval_PVarD_PVarL_VarR), Offset, Pos);
  with POC_Eval_PVarD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_PVarL_VarR(AProc, AVOffsetD, APOffsetD, AVOffsetL, APOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_PVarR, SizeOf(TOC_Eval_PVarD_PVarL_PVarR), Offset, Pos);
  with POC_Eval_PVarD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AVOffsetL: TVarStackOffset; APOffsetL: TPointerOffset; AVOffsetR: TVarStackOffset; APOffsetR: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval_PVarD_PVarL_PVarR(AProc, AVOffsetD, APOffsetD, AVOffsetL, APOffsetL, AVOffsetR, APOffsetR, o, Pos);
end;

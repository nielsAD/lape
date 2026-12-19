{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  The emitter's functions for the calls, jumps and evals: one per instruction.
}
{%MainUnit lpcodeemitter.pas}

function TLapeCodeEmitterBase._CallScript_Var(AVOffset: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallScript_Var, SizeOf(TOC_Call_Var), Pos);
  with POC_Call_Var(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffset, @VOffset);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallScript_PVar(AVOffset: TFrameOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallScript_PVar, SizeOf(TOC_Call_PVar), Pos);
  with POC_Call_PVar(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffset, @VOffset);
    _PointerOffset(APOffset, @POffset);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallScript_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallScript_Ptr, SizeOf(TOC_Call_Ptr), Pos);
  with POC_Call_Ptr(@FCode[Result])^ do
  begin
    _Pointer(APtr, @Ptr);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Var(AVOffset: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _CallScript_Var(AVOffset, AParamSize, AAOffset, Pos);
  _Opcode(ocCallImported_Var, @FCode[Result]);
end;

function TLapeCodeEmitterBase._CallImported_PVar(AVOffset: TFrameOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _CallScript_PVar(AVOffset, APOffset, AParamSize, AAOffset, Pos);
  _Opcode(ocCallImported_PVar, @FCode[Result]);
end;

function TLapeCodeEmitterBase._CallImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _CallScript_Ptr(APtr, AParamSize, AAOffset, Pos);
  _Opcode(ocCallImported_Ptr, @FCode[Result]);
end;

function TLapeCodeEmitterBase._CallImported_Var_Var(AVOffsetS: TFrameOffset; AVOffsetD: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_Var_Var, SizeOf(TOC_Call_Var_Var), Pos);
  with POC_Call_Var_Var(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffsetS, @VOffsetS);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Var_PVar(AVOffsetS: TFrameOffset; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_Var_PVar, SizeOf(TOC_Call_Var_PVar), Pos);
  with POC_Call_Var_PVar(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffsetS, @VOffsetS);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Var_Ptr(AVOffsetS: TFrameOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_Var_Ptr, SizeOf(TOC_Call_Var_Ptr), Pos);
  with POC_Call_Var_Ptr(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffsetS, @VOffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_PVar_Var(AVOffsetS: TFrameOffset; APOffsetS: TPointerOffset; AVOffsetD: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_PVar_Var, SizeOf(TOC_Call_PVar_Var), Pos);
  with POC_Call_PVar_Var(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_PVar_PVar(AVOffsetS: TFrameOffset; APOffsetS: TPointerOffset; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_PVar_PVar, SizeOf(TOC_Call_PVar_PVar), Pos);
  with POC_Call_PVar_PVar(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_PVar_Ptr(AVOffsetS: TFrameOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_PVar_Ptr, SizeOf(TOC_Call_PVar_Ptr), Pos);
  with POC_Call_PVar_Ptr(@FCode[Result])^ do
  begin
    _FrameOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TFrameOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_Ptr_Var, SizeOf(TOC_Call_Ptr_Var), Pos);
  with POC_Call_Ptr_Var(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_Ptr_PVar, SizeOf(TOC_Call_Ptr_PVar), Pos);
  with POC_Call_Ptr_PVar(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._CallImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocCallImported_Ptr_Ptr, SizeOf(TOC_Call_Ptr_Ptr), Pos);
  with POC_Call_Ptr_Ptr(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _FrameOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._JmpR(Jmp: TCodeOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocJmpR, SizeOf(TOC_JmpR), Pos);
  POC_JmpR(@FCode[Result])^.Offset := Jmp;
end;

function TLapeCodeEmitterBase._JmpR_Var(op: opCode; Jmp: TCodeOffset; AVOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_Var), Pos);
  with POC_JmpR_Var(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _FrameOffset(AVOffset, @VOffset);
  end;
end;

function TLapeCodeEmitterBase._JmpR_Ptr(op: opCode; Jmp: TCodeOffset; APtr: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_Ptr), Pos);
  with POC_JmpR_Ptr(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _Pointer(APtr, @Ptr);
  end;
end;

function TLapeCodeEmitterBase._JmpR_PVar(op: opCode; Jmp: TCodeOffset; AVOffset: TFrameOffset; APOffset: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_PVar), Pos);
  with POC_JmpR_PVar(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _FrameOffset(AVOffset, @VOffset);
    _PointerOffset(APOffset, @POffset);
  end;
end;

//jump relative if
function TLapeCodeEmitterBase._JmpRIf_Var(Jmp: TCodeOffset; VOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _JmpR_Var(ocJmpRIf_Var, Jmp, VOffset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _JmpR_Ptr(ocJmpRIf_Ptr, Jmp, Ptr, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_PVar(Jmp: TCodeOffset; VOffset: TFrameOffset; POffset: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _JmpR_PVar(ocJmpRIf_PVar, Jmp, VOffset, POffset, Pos);
end;

//jump relative if not
function TLapeCodeEmitterBase._JmpRIfNot_Var(Jmp: TCodeOffset; VOffset: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _JmpR_Var(ocJmpRIfNot_Var, Jmp, VOffset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _JmpR_Ptr(ocJmpRIfNot_Ptr, Jmp, Ptr, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_PVar(Jmp: TCodeOffset; VOffset: TFrameOffset; POffset: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _JmpR_PVar(ocJmpRIfNot_PVar, Jmp, VOffset, POffset, Pos);
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_PtrR, SizeOf(TOC_Eval_PtrD_PtrL_PtrR), Pos);
  with POC_Eval_PtrD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_VarR, SizeOf(TOC_Eval_PtrD_PtrL_VarR), Pos);
  with POC_Eval_PtrD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_PVarR, SizeOf(TOC_Eval_PtrD_PtrL_PVarR), Pos);
  with POC_Eval_PtrD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_PtrR, SizeOf(TOC_Eval_PtrD_VarL_PtrR), Pos);
  with POC_Eval_PtrD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_VarR, SizeOf(TOC_Eval_PtrD_VarL_VarR), Pos);
  with POC_Eval_PtrD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_PVarR, SizeOf(TOC_Eval_PtrD_VarL_PVarR), Pos);
  with POC_Eval_PtrD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_PtrR, SizeOf(TOC_Eval_PtrD_PVarL_PtrR), Pos);
  with POC_Eval_PtrD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_VarR, SizeOf(TOC_Eval_PtrD_PVarL_VarR), Pos);
  with POC_Eval_PtrD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_PVarR, SizeOf(TOC_Eval_PtrD_PVarL_PVarR), Pos);
  with POC_Eval_PtrD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APtrL, APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_PtrR, SizeOf(TOC_Eval_VarD_PtrL_PtrR), Pos);
  with POC_Eval_VarD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_VarR, SizeOf(TOC_Eval_VarD_PtrL_VarR), Pos);
  with POC_Eval_VarD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_PVarR, SizeOf(TOC_Eval_VarD_PtrL_PVarR), Pos);
  with POC_Eval_VarD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_VarL_PtrR, SizeOf(TOC_Eval_VarD_VarL_PtrR), Pos);
  with POC_Eval_VarD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_VarL_VarR, SizeOf(TOC_Eval_VarD_VarL_VarR), Pos);
  with POC_Eval_VarD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_VarL_PVarR, SizeOf(TOC_Eval_VarD_VarL_PVarR), Pos);
  with POC_Eval_VarD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_PtrR, SizeOf(TOC_Eval_VarD_PVarL_PtrR), Pos);
  with POC_Eval_VarD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_VarR, SizeOf(TOC_Eval_VarD_PVarL_VarR), Pos);
  with POC_Eval_VarD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_PVarR, SizeOf(TOC_Eval_VarD_PVarL_PVarR), Pos);
  with POC_Eval_VarD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; APtrL, APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_PtrR, SizeOf(TOC_Eval_PVarD_PtrL_PtrR), Pos);
  with POC_Eval_PVarD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_VarR, SizeOf(TOC_Eval_PVarD_PtrL_VarR), Pos);
  with POC_Eval_PVarD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _Pointer(APtrL, @PtrL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; APtrL: Pointer; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_PVarR, SizeOf(TOC_Eval_PVarD_PtrL_PVarR), Pos);
  with POC_Eval_PVarD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _Pointer(APtrL, @PtrL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_PtrR, SizeOf(TOC_Eval_PVarD_VarL_PtrR), Pos);
  with POC_Eval_PVarD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_VarR, SizeOf(TOC_Eval_PVarD_VarL_VarR), Pos);
  with POC_Eval_PVarD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL, AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_PVarR, SizeOf(TOC_Eval_PVarD_VarL_PVarR), Pos);
  with POC_Eval_PVarD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; APtrR: Pointer; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_PtrR, SizeOf(TOC_Eval_PVarD_PVarL_PtrR), Pos);
  with POC_Eval_PVarD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_VarR, SizeOf(TOC_Eval_PVarD_PVarL_VarR), Pos);
  with POC_Eval_PVarD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval_PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TFrameOffset; APOffsetD: TPointerOffset; AVOffsetL: TFrameOffset; APOffsetL: TPointerOffset; AVOffsetR: TFrameOffset; APOffsetR: TPointerOffset; const Pos: TDocPos): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_PVarR, SizeOf(TOC_Eval_PVarD_PVarL_PVarR), Pos);
  with POC_Eval_PVarD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _FrameOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _FrameOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APOffsetL, @POffsetL);
    _FrameOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APOffsetR, @POffsetR);
  end;
end;


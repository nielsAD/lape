{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  The emitter's functions for the calls, jumps and evals: one per instruction.
}
{%MainUnit lpcodeemitter.pas}

function TLapeCodeEmitterBase._IncCall_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocIncCall_Var, SizeOf(TOC_Invoke_Var), Offset, Pos);
  with POC_Invoke_Var(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffset, @VOffset);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._IncCall_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocIncCall_PVar, SizeOf(TOC_Invoke_PVar), Offset, Pos);
  with POC_Invoke_PVar(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffset, @VOffset);
    _PointerOffset(APOffset, @POffset);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._IncCall_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocIncCall_Ptr, SizeOf(TOC_Invoke_Ptr), Offset, Pos);
  with POC_Invoke_Ptr(@FCode[Result])^ do
  begin
    _Pointer(APtr, @Ptr);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _IncCall_Var(AVOffset, AParamSize, AAOffset, Offset, Pos);
  _Opcode(ocInvokeImported_Var, @FCode[Result]);
end;

function TLapeCodeEmitterBase._InvokeImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _IncCall_PVar(AVOffset, APOffset, AParamSize, AAOffset, Offset, Pos);
  _Opcode(ocInvokeImported_PVar, @FCode[Result]);
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _IncCall_Ptr(APtr, AParamSize, AAOffset, Offset, Pos);
  _Opcode(ocInvokeImported_Ptr, @FCode[Result]);
end;

function TLapeCodeEmitterBase._InvokeImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Var_Var, SizeOf(TOC_Invoke_Var_Var), Offset, Pos);
  with POC_Invoke_Var_Var(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Var_PVar, SizeOf(TOC_Invoke_Var_PVar), Offset, Pos);
  with POC_Invoke_Var_PVar(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Var_Ptr, SizeOf(TOC_Invoke_Var_Ptr), Offset, Pos);
  with POC_Invoke_Var_Ptr(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_PVar_Var, SizeOf(TOC_Invoke_PVar_Var), Offset, Pos);
  with POC_Invoke_PVar_Var(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_PVar_PVar, SizeOf(TOC_Invoke_PVar_PVar), Offset, Pos);
  with POC_Invoke_PVar_PVar(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_PVar_Ptr, SizeOf(TOC_Invoke_PVar_Ptr), Offset, Pos);
  with POC_Invoke_PVar_Ptr(@FCode[Result])^ do
  begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Ptr_Var, SizeOf(TOC_Invoke_Ptr_Var), Offset, Pos);
  with POC_Invoke_Ptr_Var(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Ptr_PVar, SizeOf(TOC_Invoke_Ptr_PVar), Offset, Pos);
  with POC_Invoke_Ptr_PVar(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Ptr_Ptr, SizeOf(TOC_Invoke_Ptr_Ptr), Offset, Pos);
  with POC_Invoke_Ptr_Ptr(@FCode[Result])^ do
  begin
    _Pointer(APtrS, @PtrS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
end;

function TLapeCodeEmitterBase._IncCall_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _IncCall_Var(AVOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._IncCall_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _IncCall_PVar(AVOffset, APOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._IncCall_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _IncCall_Ptr(APtr, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Var(AVOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_PVar(AVOffset, APOffset, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Ptr(APtr, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Var_Var(AVOffsetS, AVOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Var_PVar(AVOffsetS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Var_Ptr(AVOffsetS, APtrD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_PVar_Var(AVOffsetS, APOffsetS, AVOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_PVar_PVar(AVOffsetS, APOffsetS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_PVar_Ptr(AVOffsetS, APOffsetS, APtrD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Ptr_Var(APtrS, AVOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Ptr_PVar(APtrS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _InvokeImported_Ptr_Ptr(APtrS, APtrD, AParamSize, AAOffset, o, Pos);
end;

function TLapeCodeEmitterBase._JmpR(Jmp: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocJmpR, SizeOf(TOC_JmpR), Offset, Pos);
  POC_JmpR(@FCode[Result])^.Offset := Jmp;
end;

function TLapeCodeEmitterBase._JmpR_Var(op: opCode; Jmp: TCodeOffset; AVarStackOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_Var), Offset, Pos);
  with POC_JmpR_Var(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _VarStackOffset(AVarStackOffset, @VarStackOffset);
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

function TLapeCodeEmitterBase._JmpR_PVar(op: opCode; Jmp: TCodeOffset; AVarStackOffset: TVarStackOffset; APointerOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_PVar), Offset, Pos);
  with POC_JmpR_PVar(@FCode[Result])^ do
  begin
    _CodeOffset(Jmp, @Offset);
    _VarStackOffset(AVarStackOffset, @VarStackOffset);
    _PointerOffset(APointerOffset, @PointerOffset);
  end;
end;

//jump relative if
function TLapeCodeEmitterBase._JmpRIf_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Var(ocJmpRIf_Var, Jmp, VarStackOffset, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Ptr(ocJmpRIf_Ptr, Jmp, Ptr, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_PVar(ocJmpRIf_PVar, Jmp, VarStackOffset, PointerOffset, Offset, Pos);
end;

//jump relative if not
function TLapeCodeEmitterBase._JmpRIfNot_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Var(ocJmpRIfNot_Var, Jmp, VarStackOffset, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_Ptr(ocJmpRIfNot_Ptr, Jmp, Ptr, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _JmpR_PVar(ocJmpRIfNot_PVar, Jmp, VarStackOffset, PointerOffset, Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpR(Jmp: TCodeOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpR(Jmp, o, Pos);
end;

//jump relative if
function TLapeCodeEmitterBase._JmpRIf_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIf_Var(Jmp, VarStackOffset, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIf_Ptr(Jmp, Ptr, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIf_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIf_PVar(Jmp, VarStackOffset, PointerOffset, o, Pos);
end;

//jump relative if not
function TLapeCodeEmitterBase._JmpRIfNot_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIfNot_Var(Jmp, VarStackOffset, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIfNot_Ptr(Jmp, Ptr, o, Pos);
end;

function TLapeCodeEmitterBase._JmpRIfNot_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _JmpRIfNot_PVar(Jmp, VarStackOffset, PointerOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_PtrR, SizeOf(TOC_Eval__PtrD_PtrL_PtrR), Offset, Pos);
  with POC_Eval__PtrD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_PtrL_PtrR(AProc, APtrD, APtrL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_VarR, SizeOf(TOC_Eval__PtrD_PtrL_VarR), Offset, Pos);
  with POC_Eval__PtrD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_PtrL_VarR(AProc, APtrD, APtrL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PtrL_PVarR, SizeOf(TOC_Eval__PtrD_PtrL_PVarR), Offset, Pos);
  with POC_Eval__PtrD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_PtrL_PVarR(AProc, APtrD, APtrL, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_PtrR, SizeOf(TOC_Eval__PtrD_VarL_PtrR), Offset, Pos);
  with POC_Eval__PtrD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_VarL_PtrR(AProc, APtrD, AVOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_VarR, SizeOf(TOC_Eval__PtrD_VarL_VarR), Offset, Pos);
  with POC_Eval__PtrD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_VarL_VarR(AProc, APtrD, AVOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_VarL_PVarR, SizeOf(TOC_Eval__PtrD_VarL_PVarR), Offset, Pos);
  with POC_Eval__PtrD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_VarL_PVarR(AProc, APtrD, AVOffsetL, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_PtrR, SizeOf(TOC_Eval__PtrD_PVarL_PtrR), Offset, Pos);
  with POC_Eval__PtrD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_PVarL_PtrR(AProc, APtrD, AVOffsetL, APLeftOffset, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_VarR, SizeOf(TOC_Eval__PtrD_PVarL_VarR), Offset, Pos);
  with POC_Eval__PtrD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_PVarL_VarR(AProc, APtrD, AVOffsetL, APLeftOffset, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PtrD_PVarL_PVarR, SizeOf(TOC_Eval__PtrD_PVarL_PVarR), Offset, Pos);
  with POC_Eval__PtrD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PtrD_PVarL_PVarR(AProc, APtrD, AVOffsetL, APLeftOffset, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_PtrR, SizeOf(TOC_Eval__VarD_PtrL_PtrR), Offset, Pos);
  with POC_Eval__VarD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_PtrL_PtrR(AProc, AVOffsetD, APtrL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_VarR, SizeOf(TOC_Eval__VarD_PtrL_VarR), Offset, Pos);
  with POC_Eval__VarD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_PtrL_VarR(AProc, AVOffsetD, APtrL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PtrL_PVarR, SizeOf(TOC_Eval__VarD_PtrL_PVarR), Offset, Pos);
  with POC_Eval__VarD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_PtrL_PVarR(AProc, AVOffsetD, APtrL, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_VarL_PtrR, SizeOf(TOC_Eval__VarD_VarL_PtrR), Offset, Pos);
  with POC_Eval__VarD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_VarL_PtrR(AProc, AVOffsetD, AVOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_VarL_VarR, SizeOf(TOC_Eval__VarD_VarL_VarR), Offset, Pos);
  with POC_Eval__VarD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_VarL_VarR(AProc, AVOffsetD, AVOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_VarL_PVarR, SizeOf(TOC_Eval__VarD_VarL_PVarR), Offset, Pos);
  with POC_Eval__VarD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_VarL_PVarR(AProc, AVOffsetD, AVOffsetL, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_PtrR, SizeOf(TOC_Eval__VarD_PVarL_PtrR), Offset, Pos);
  with POC_Eval__VarD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_PVarL_PtrR(AProc, AVOffsetD, AVOffsetL, APLeftOffset, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_VarR, SizeOf(TOC_Eval__VarD_PVarL_VarR), Offset, Pos);
  with POC_Eval__VarD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_PVarL_VarR(AProc, AVOffsetD, AVOffsetL, APLeftOffset, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_VarD_PVarL_PVarR, SizeOf(TOC_Eval__VarD_PVarL_PVarR), Offset, Pos);
  with POC_Eval__VarD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__VarD_PVarL_PVarR(AProc, AVOffsetD, AVOffsetL, APLeftOffset, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_PtrR, SizeOf(TOC_Eval__PVarD_PtrL_PtrR), Offset, Pos);
  with POC_Eval__PVarD_PtrL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_PtrL_PtrR(AProc, AVOffsetD, APDestOffset, APtrL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_VarR, SizeOf(TOC_Eval__PVarD_PtrL_VarR), Offset, Pos);
  with POC_Eval__PVarD_PtrL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_PtrL_VarR(AProc, AVOffsetD, APDestOffset, APtrL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PtrL_PVarR, SizeOf(TOC_Eval__PVarD_PtrL_PVarR), Offset, Pos);
  with POC_Eval__PVarD_PtrL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_PtrL_PVarR(AProc, AVOffsetD, APDestOffset, APtrL, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_PtrR, SizeOf(TOC_Eval__PVarD_VarL_PtrR), Offset, Pos);
  with POC_Eval__PVarD_VarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_VarL_PtrR(AProc, AVOffsetD, APDestOffset, AVOffsetL, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_VarR, SizeOf(TOC_Eval__PVarD_VarL_VarR), Offset, Pos);
  with POC_Eval__PVarD_VarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_VarL_VarR(AProc, AVOffsetD, APDestOffset, AVOffsetL, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_VarL_PVarR, SizeOf(TOC_Eval__PVarD_VarL_PVarR), Offset, Pos);
  with POC_Eval__PVarD_VarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_VarL_PVarR(AProc, AVOffsetD, APDestOffset, AVOffsetL, AVOffsetR, APRightOffset, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_PtrR, SizeOf(TOC_Eval__PVarD_PVarL_PtrR), Offset, Pos);
  with POC_Eval__PVarD_PVarL_PtrR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _Pointer(APtrR, @PtrR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_PVarL_PtrR(AProc, AVOffsetD, APDestOffset, AVOffsetL, APLeftOffset, APtrR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_VarR, SizeOf(TOC_Eval__PVarD_PVarL_VarR), Offset, Pos);
  with POC_Eval__PVarD_PVarL_VarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_PVarL_VarR(AProc, AVOffsetD, APDestOffset, AVOffsetL, APLeftOffset, AVOffsetR, o, Pos);
end;

function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEval_PVarD_PVarL_PVarR, SizeOf(TOC_Eval__PVarD_PVarL_PVarR), Offset, Pos);
  with POC_Eval__PVarD_PVarL_PVarR(@FCode[Result])^ do
  begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
end;

function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := -1;
  Result := _Eval__PVarD_PVarL_PVarR(AProc, AVOffsetD, APDestOffset, AVOffsetL, APLeftOffset, AVOffsetR, APRightOffset, o, Pos);
end;

{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Evaluation bodies for emitter class.
}
{%MainUnit lpcodeemitter.pas}

function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_PtrL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_PtrL_PtrR));
  with POC_Eval__PtrD_PtrL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_PtrL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_PtrL_PtrR(AProc,APtrD,APtrL,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_PtrL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_PtrL_VarR));
  with POC_Eval__PtrD_PtrL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_PtrL_VarR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_PtrL_VarR(AProc,APtrD,APtrL,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_PtrL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_PtrL_PVarR));
  with POC_Eval__PtrD_PtrL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_PtrL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_PtrL_PVarR(AProc,APtrD,APtrL,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_VarL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_VarL_PtrR));
  with POC_Eval__PtrD_VarL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_VarL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_VarL_PtrR(AProc,APtrD,AVOffsetL,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_VarL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_VarL_VarR));
  with POC_Eval__PtrD_VarL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_VarL_VarR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_VarL_VarR(AProc,APtrD,AVOffsetL,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_VarL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_VarL_PVarR));
  with POC_Eval__PtrD_VarL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_VarL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_VarL_PVarR(AProc,APtrD,AVOffsetL,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_PVarL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_PVarL_PtrR));
  with POC_Eval__PtrD_PVarL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_PVarL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_PVarL_PtrR(AProc,APtrD,AVOffsetL,APLeftOffset,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_PVarL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_PVarL_VarR));
  with POC_Eval__PtrD_PVarL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_PVarL_VarR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_PVarL_VarR(AProc,APtrD,AVOffsetL,APLeftOffset,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PtrD_PVarL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PtrD_PVarL_PVarR));
  with POC_Eval__PtrD_PVarL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _Pointer(APtrD, @PtrD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PtrD_PVarL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PtrD_PVarL_PVarR(AProc,APtrD,AVOffsetL,APLeftOffset,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_PtrL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_PtrL_PtrR));
  with POC_Eval__VarD_PtrL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_PtrL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_PtrL_PtrR(AProc,AVOffsetD,APtrL,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_PtrL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_PtrL_VarR));
  with POC_Eval__VarD_PtrL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_PtrL_VarR));
end;
function TLapeCodeEmitterBase._Eval__VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_PtrL_VarR(AProc,AVOffsetD,APtrL,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_PtrL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_PtrL_PVarR));
  with POC_Eval__VarD_PtrL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_PtrL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_PtrL_PVarR(AProc,AVOffsetD,APtrL,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_VarL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_VarL_PtrR));
  with POC_Eval__VarD_VarL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_VarL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_VarL_PtrR(AProc,AVOffsetD,AVOffsetL,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_VarL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_VarL_VarR));
  with POC_Eval__VarD_VarL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_VarL_VarR));
end;
function TLapeCodeEmitterBase._Eval__VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_VarL_VarR(AProc,AVOffsetD,AVOffsetL,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_VarL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_VarL_PVarR));
  with POC_Eval__VarD_VarL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_VarL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_VarL_PVarR(AProc,AVOffsetD,AVOffsetL,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_PVarL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_PVarL_PtrR));
  with POC_Eval__VarD_PVarL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_PVarL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_PVarL_PtrR(AProc,AVOffsetD,AVOffsetL,APLeftOffset,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_PVarL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_PVarL_VarR));
  with POC_Eval__VarD_PVarL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_PVarL_VarR));
end;
function TLapeCodeEmitterBase._Eval__VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_PVarL_VarR(AProc,AVOffsetD,AVOffsetL,APLeftOffset,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_VarD_PVarL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__VarD_PVarL_PVarR));
  with POC_Eval__VarD_PVarL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__VarD_PVarL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__VarD_PVarL_PVarR(AProc,AVOffsetD,AVOffsetL,APLeftOffset,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_PtrL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_PtrL_PtrR));
  with POC_Eval__PVarD_PtrL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _Pointer(APtrL, @PtrL);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_PtrL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_PtrL_PtrR(AProc,AVOffsetD,APDestOffset,APtrL,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_PtrL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_PtrL_VarR));
  with POC_Eval__PVarD_PtrL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_PtrL_VarR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_PtrL_VarR(AProc,AVOffsetD,APDestOffset,APtrL,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_PtrL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_PtrL_PVarR));
  with POC_Eval__PVarD_PtrL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _Pointer(APtrL, @PtrL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_PtrL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_PtrL_PVarR(AProc,AVOffsetD,APDestOffset,APtrL,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_VarL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_VarL_PtrR));
  with POC_Eval__PVarD_VarL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_VarL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_VarL_PtrR(AProc,AVOffsetD,APDestOffset,AVOffsetL,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_VarL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_VarL_VarR));
  with POC_Eval__PVarD_VarL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_VarL_VarR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_VarL_VarR(AProc,AVOffsetD,APDestOffset,AVOffsetL,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_VarL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_VarL_PVarR));
  with POC_Eval__PVarD_VarL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_VarL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_VarL_PVarR(AProc,AVOffsetD,APDestOffset,AVOffsetL,AVOffsetR,APRightOffset,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_PVarL_PtrR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_PVarL_PtrR));
  with POC_Eval__PVarD_PVarL_PtrR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _Pointer(APtrR, @PtrR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_PVarL_PtrR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_PVarL_PtrR(AProc,AVOffsetD,APDestOffset,AVOffsetL,APLeftOffset,APtrR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_PVarL_VarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_PVarL_VarR));
  with POC_Eval__PVarD_PVarL_VarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_PVarL_VarR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_PVarL_VarR(AProc,AVOffsetD,APDestOffset,AVOffsetL,APLeftOffset,AVOffsetR,o,Pos); end;
function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; begin
  Result := _op(ocEval_PVarD_PVarL_PVarR, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Eval__PVarD_PVarL_PVarR));
  with POC_Eval__PVarD_PVarL_PVarR(@FCode[Offset])^ do begin
    _EvalProc(AProc, {$IFNDEF FPC}@{$ENDIF}@Proc);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APDestOffset, @PDestOffset);
    _VarStackOffset(AVOffsetL, @VOffsetL);
    _PointerOffset(APLeftOffset, @PLeftOffset);
    _VarStackOffset(AVOffsetR, @VOffsetR);
    _PointerOffset(APRightOffset, @PRightOffset);
  end;
  Inc(Offset, SizeOf(TOC_Eval__PVarD_PVarL_PVarR));
end;
function TLapeCodeEmitterBase._Eval__PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; var o: Integer; begin o := -1; Result := _Eval__PVarD_PVarL_PVarR(AProc,AVOffsetD,APDestOffset,AVOffsetL,APLeftOffset,AVOffsetR,APRightOffset,o,Pos); end;

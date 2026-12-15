{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  All the evaluation related handling functions.
}
{%MainUnit lpinterpreter.pas}

function DoEval__PtrD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PtrL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, PtrL, PtrR);
  Result := Code + SizeOf(TOC_Eval__PtrD_PtrL_PtrR) + ocSize;
end;
function DoEval__PtrD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PtrL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, PtrL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__PtrD_PtrL_VarR) + ocSize;
end;
function DoEval__PtrD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PtrL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, PtrL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__PtrD_PtrL_PVarR) + ocSize;
end;
function DoEval__PtrD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_VarL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, Frame + VOffsetL, PtrR);
  Result := Code + SizeOf(TOC_Eval__PtrD_VarL_PtrR) + ocSize;
end;
function DoEval__PtrD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_VarL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, Frame + VOffsetL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__PtrD_VarL_VarR) + ocSize;
end;
function DoEval__PtrD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_VarL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, Frame + VOffsetL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__PtrD_VarL_PVarR) + ocSize;
end;
function DoEval__PtrD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PVarL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), PtrR);
  Result := Code + SizeOf(TOC_Eval__PtrD_PVarL_PtrR) + ocSize;
end;
function DoEval__PtrD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PVarL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__PtrD_PVarL_VarR) + ocSize;
end;
function DoEval__PtrD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PVarL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(PtrD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__PtrD_PVarL_PVarR) + ocSize;
end;
function DoEval__VarD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PtrL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, PtrL, PtrR);
  Result := Code + SizeOf(TOC_Eval__VarD_PtrL_PtrR) + ocSize;
end;
function DoEval__VarD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PtrL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, PtrL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__VarD_PtrL_VarR) + ocSize;
end;
function DoEval__VarD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PtrL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, PtrL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__VarD_PtrL_PVarR) + ocSize;
end;
function DoEval__VarD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_VarL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, Frame + VOffsetL, PtrR);
  Result := Code + SizeOf(TOC_Eval__VarD_VarL_PtrR) + ocSize;
end;
function DoEval__VarD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_VarL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, Frame + VOffsetL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__VarD_VarL_VarR) + ocSize;
end;
function DoEval__VarD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_VarL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, Frame + VOffsetL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__VarD_VarL_PVarR) + ocSize;
end;
function DoEval__VarD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PVarL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), PtrR);
  Result := Code + SizeOf(TOC_Eval__VarD_PVarL_PtrR) + ocSize;
end;
function DoEval__VarD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PVarL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__VarD_PVarL_VarR) + ocSize;
end;
function DoEval__VarD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PVarL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(Frame + VOffsetD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__VarD_PVarL_PVarR) + ocSize;
end;
function DoEval__PVarD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PtrL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), PtrL, PtrR);
  Result := Code + SizeOf(TOC_Eval__PVarD_PtrL_PtrR) + ocSize;
end;
function DoEval__PVarD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PtrL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), PtrL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__PVarD_PtrL_VarR) + ocSize;
end;
function DoEval__PVarD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PtrL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), PtrL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__PVarD_PtrL_PVarR) + ocSize;
end;
function DoEval__PVarD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_VarL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), Frame + VOffsetL, PtrR);
  Result := Code + SizeOf(TOC_Eval__PVarD_VarL_PtrR) + ocSize;
end;
function DoEval__PVarD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_VarL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), Frame + VOffsetL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__PVarD_VarL_VarR) + ocSize;
end;
function DoEval__PVarD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_VarL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), Frame + VOffsetL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__PVarD_VarL_PVarR) + ocSize;
end;
function DoEval__PVarD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PVarL_PtrR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), PtrR);
  Result := Code + SizeOf(TOC_Eval__PVarD_PVarL_PtrR) + ocSize;
end;
function DoEval__PVarD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PVarL_VarR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval__PVarD_PVarL_VarR) + ocSize;
end;
function DoEval__PVarD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PVarL_PVarR(PtrUInt(Code) + ocSize)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + PDestOffset), Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + PLeftOffset), Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + PRightOffset));
  Result := Code + SizeOf(TOC_Eval__PVarD_PVarL_PVarR) + ocSize;
end;

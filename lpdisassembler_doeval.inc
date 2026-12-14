{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  This include prints all the evaluation related opcodes in the bytecode.
}
{%MainUnit lpdisassembler.pas}

procedure DoEval__PtrD_PtrL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PtrL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), IntToStr(PtrL), IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__PtrD_PtrL_PtrR) + ocSize);
end;
procedure DoEval__PtrD_PtrL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PtrL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), IntToStr(PtrL), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__PtrD_PtrL_VarR) + ocSize);
end;
procedure DoEval__PtrD_PtrL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PtrL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), IntToStr(PtrL), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__PtrD_PtrL_PVarR) + ocSize);
end;
procedure DoEval__PtrD_VarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_VarL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__PtrD_VarL_PtrR) + ocSize);
end;
procedure DoEval__PtrD_VarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_VarL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__PtrD_VarL_VarR) + ocSize);
end;
procedure DoEval__PtrD_VarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_VarL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__PtrD_VarL_PVarR) + ocSize);
end;
procedure DoEval__PtrD_PVarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PVarL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__PtrD_PVarL_PtrR) + ocSize);
end;
procedure DoEval__PtrD_PVarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PVarL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__PtrD_PVarL_VarR) + ocSize);
end;
procedure DoEval__PtrD_PVarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PtrD_PVarL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__PtrD_PVarL_PVarR) + ocSize);
end;
procedure DoEval__VarD_PtrL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PtrL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', IntToStr(PtrL), IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__VarD_PtrL_PtrR) + ocSize);
end;
procedure DoEval__VarD_PtrL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PtrL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', IntToStr(PtrL), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__VarD_PtrL_VarR) + ocSize);
end;
procedure DoEval__VarD_PtrL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PtrL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', IntToStr(PtrL), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__VarD_PtrL_PVarR) + ocSize);
end;
procedure DoEval__VarD_VarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_VarL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__VarD_VarL_PtrR) + ocSize);
end;
procedure DoEval__VarD_VarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_VarL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__VarD_VarL_VarR) + ocSize);
end;
procedure DoEval__VarD_VarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_VarL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__VarD_VarL_PVarR) + ocSize);
end;
procedure DoEval__VarD_PVarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PVarL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__VarD_PVarL_PtrR) + ocSize);
end;
procedure DoEval__VarD_PVarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PVarL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__VarD_PVarL_VarR) + ocSize);
end;
procedure DoEval__VarD_PVarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__VarD_PVarL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__VarD_PVarL_PVarR) + ocSize);
end;
procedure DoEval__PVarD_PtrL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PtrL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), IntToStr(PtrL), IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__PVarD_PtrL_PtrR) + ocSize);
end;
procedure DoEval__PVarD_PtrL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PtrL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), IntToStr(PtrL), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__PVarD_PtrL_VarR) + ocSize);
end;
procedure DoEval__PVarD_PtrL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PtrL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), IntToStr(PtrL), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__PVarD_PtrL_PVarR) + ocSize);
end;
procedure DoEval__PVarD_VarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_VarL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__PVarD_VarL_PtrR) + ocSize);
end;
procedure DoEval__PVarD_VarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_VarL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__PVarD_VarL_VarR) + ocSize);
end;
procedure DoEval__PVarD_VarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_VarL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__PVarD_VarL_PVarR) + ocSize);
end;
procedure DoEval__PVarD_PVarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PVarL_PtrR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), IntToStr(PtrR)]);
  Inc(Code, SizeOf(TOC_Eval__PVarD_PVarL_PtrR) + ocSize);
end;
procedure DoEval__PVarD_PVarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PVarL_VarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
  Inc(Code, SizeOf(TOC_Eval__PVarD_PVarL_VarR) + ocSize);
end;
procedure DoEval__PVarD_PVarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF} begin
  with POC_Eval__PVarD_PVarL_PVarR(PtrUInt(Code) + ocSize)^ do
    _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
  Inc(Code, SizeOf(TOC_Eval__PVarD_PVarL_PVarR) + ocSize);
end;

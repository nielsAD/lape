{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  This include prints all the jump related opcodes in the bytecode.
}
{%MainUnit lpdisassembler.pas}

procedure DoJmpR; {$IFDEF FPC}{$IFDEF Lape_Inline}inline;{$ENDIF}{$ENDIF}
begin
  _WriteLn('JumpToRelative $%x', [PtrInt(Code - CodeBase) + POC_JmpR(Code)^.Offset]);
  Inc(Code, SizeOf(TOC_JmpR));
end;

//jump relative if
procedure DoJmpRIf_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Var(Code)^ do
    _WriteLn('JumpToRelativeIf VarStack[VarStackPos + %d] $%x', [VarStackOffset, PtrInt(Code - CodeBase) + Offset]);
  Inc(Code, SizeOf(TOC_JmpR_Var));
end;

procedure DoJmpRIf_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Ptr(Code)^ do
    _WriteLn('JumpToRelativeIf %s $%x', [IntToStr(Ptr), PtrInt(Code - CodeBase) + Offset]);
  Inc(Code, SizeOf(TOC_JmpR_Ptr));
end;

procedure DoJmpRIf_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_PVar(Code)^ do
    _WriteLn('JumpToRelativeIf (VarStack[VarStackPos + %d])^+%d $%x', [VarStackOffset, PointerOffset, PtrInt(Code - CodeBase) + Offset]);
  Inc(Code, SizeOf(TOC_JmpR_PVar));
end;

//jump relative if not
procedure DoJmpRIfNot_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Var(Code)^ do
    _WriteLn('JumpToRelativeIfNot VarStack[VarStackPos + %d] $%x', [VarStackOffset, PtrInt(Code - CodeBase) + Offset]);
  Inc(Code, SizeOf(TOC_JmpR_Var));
end;

procedure DoJmpRIfNot_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Ptr(Code)^ do
    _WriteLn('JumpToRelativeIfNot %s $%x', [IntToStr(Ptr), PtrInt(Code - CodeBase) + Offset]);
  Inc(Code, SizeOf(TOC_JmpR_Ptr));
end;

procedure DoJmpRIfNot_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_PVar(Code)^ do
    _WriteLn('JumpToRelativeIfNot (VarStack[VarStackPos + %d])^+%d $%x', [VarStackOffset, PointerOffset, PtrInt(Code - CodeBase) + Offset]);
  Inc(Code, SizeOf(TOC_JmpR_PVar));
end;

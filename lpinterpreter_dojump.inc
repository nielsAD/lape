{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  All the jump related handling functions.
}
{%MainUnit lpinterpreter.pas}

function DoJmpR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  Result := Code + PCodeOffset(PtrUInt(Code) + ocSize)^;
end;

//jump relative if
function DoJmpRIf_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Var(PtrUInt(Code) + ocSize)^ do
    if (PUInt8(Frame + VarStackOffset)^ <> 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Var) + ocSize;
end;

function DoJmpRIf_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Ptr(PtrUInt(Code) + ocSize)^ do
    if (PUInt8(Ptr)^ <> 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Ptr) + ocSize;
end;

function DoJmpRIf_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_PVar(PtrUInt(Code) + ocSize)^ do
    if (PUInt8(PtrInt(PPointer(Frame + VarStackOffset)^) + PointerOffset)^ <> 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_PVar) + ocSize;
end;

//jump relative if not
function DoJmpRIfNot_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Var(PtrUInt(Code) + ocSize)^ do
    if (PUInt8(Frame + VarStackOffset)^ = 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Var) + ocSize;
end;

function DoJmpRIfNot_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Ptr(PtrUInt(Code) + ocSize)^ do
    if (PUInt8(Ptr)^ = 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Ptr) + ocSize;
end;

function DoJmpRIfNot_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_PVar(PtrUInt(Code) + ocSize)^ do
    if (PUInt8(PtrInt(PPointer(Frame + VarStackOffset)^) + PointerOffset)^ = 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_PVar) + ocSize;
end;

{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Jump bodies for emitter class.
}
{%MainUnit lpcodeemitter.pas}

function TLapeCodeEmitterBase._JmpR(Jmp: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocJmpR, SizeOf(TOC_JmpR), Offset, Pos);
  POC_JmpR(@FCode[Result])^.Offset := Jmp;
end;

function TLapeCodeEmitterBase._JmpR_Var(op: opCode; Jmp: TCodeOffset; AVarStackOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_Var), Offset, Pos);
  with POC_JmpR_Var(@FCode[Result])^ do begin
    _CodeOffset(Jmp, @Offset);
    _VarStackOffset(AVarStackOffset, @VarStackOffset);
  end;
end;

function TLapeCodeEmitterBase._JmpR_Ptr(op: opCode; Jmp: TCodeOffset; APtr: Pointer; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_Ptr), Offset, Pos);
  with POC_JmpR_Ptr(@FCode[Result])^ do begin
    _CodeOffset(Jmp, @Offset);
    _Pointer(APtr, @Ptr);
  end;
end;

function TLapeCodeEmitterBase._JmpR_PVar(op: opCode; Jmp: TCodeOffset; AVarStackOffset: TVarStackOffset; APointerOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Result := _op(op, SizeOf(TOC_JmpR_PVar), Offset, Pos);
  with POC_JmpR_PVar(@FCode[Result])^ do begin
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
  var o: Integer; begin o := -1; Result := _JmpR(Jmp, o, Pos); end;

//jump relative if
function TLapeCodeEmitterBase._JmpRIf_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpRIf_Var(Jmp, VarStackOffset, o, Pos); end;

function TLapeCodeEmitterBase._JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpRIf_Ptr(Jmp, Ptr, o, Pos); end;

function TLapeCodeEmitterBase._JmpRIf_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpRIf_PVar(Jmp, VarStackOffset, PointerOffset, o, Pos); end;

//jump relative if not
function TLapeCodeEmitterBase._JmpRIfNot_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpRIfNot_Var(Jmp, VarStackOffset, o, Pos); end;

function TLapeCodeEmitterBase._JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpRIfNot_Ptr(Jmp, Ptr, o, Pos); end;

function TLapeCodeEmitterBase._JmpRIfNot_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpRIfNot_PVar(Jmp, VarStackOffset, PointerOffset, o, Pos); end;

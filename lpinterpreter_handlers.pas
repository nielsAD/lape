{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  The handlers of the imported calls, jumps and evals, which RunLoop runs.
}
unit lpinterpreter_handlers;

{$I lape.inc}

interface

uses
  lptypes, lpinterpreter_types;

// invoke proc
function DoCallImported_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
// invoke func
function DoCallImported_Var_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_Var_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_Var_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_PVar_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_PVar_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_PVar_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_Ptr_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_Ptr_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoCallImported_Ptr_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
//jump relative
function DoJmpR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
//jump relative if
function DoJmpRIf_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoJmpRIf_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoJmpRIf_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
//jump relative if not
function DoJmpRIfNot_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoJmpRIfNot_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoJmpRIfNot_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
// evalprocs
function DoEval_PtrD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PtrD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_VarD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
function DoEval_PVarD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}

implementation

function DoCallImported_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Var(Code)^ do
    TLapeImportedProc(PPointer(Frame + VOffset)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Call_Var);
end;

function DoCallImported_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_PVar(Code)^ do
    TLapeImportedProc(PPointer(PtrInt(PPointer(Frame + VOffset)^) + POffset)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Call_PVar);
end;

function DoCallImported_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Ptr(Code)^ do
    TLapeImportedProc(PPointer(Ptr)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Call_Ptr);
end;

function DoCallImported_Var_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Var_Var(Code)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Call_Var_Var);
end;

function DoCallImported_Var_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Var_PVar(Code)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Call_Var_PVar);
end;

function DoCallImported_Var_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Var_Ptr(Code)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Call_Var_Ptr);
end;

function DoCallImported_PVar_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_PVar_Var(Code)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Call_PVar_Var);
end;

function DoCallImported_PVar_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_PVar_PVar(Code)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Call_PVar_PVar);
end;

function DoCallImported_PVar_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_PVar_Ptr(Code)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Call_PVar_Ptr);
end;

function DoCallImported_Ptr_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Ptr_Var(Code)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Call_Ptr_Var);
end;

function DoCallImported_Ptr_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Ptr_PVar(Code)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Call_Ptr_PVar);
end;

function DoCallImported_Ptr_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Call_Ptr_Ptr(Code)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Call_Ptr_Ptr);
end;

function DoJmpR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  Result := Code + POC_JmpR(Code)^.Offset;
end;

//jump relative if
function DoJmpRIf_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Var(Code)^ do
    if (PUInt8(Frame + VOffset)^ <> 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Var);
end;

function DoJmpRIf_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Ptr(Code)^ do
    if (PUInt8(Ptr)^ <> 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Ptr);
end;

function DoJmpRIf_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_PVar(Code)^ do
    if (PUInt8(PtrInt(PPointer(Frame + VOffset)^) + POffset)^ <> 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_PVar);
end;

//jump relative if not
function DoJmpRIfNot_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Var(Code)^ do
    if (PUInt8(Frame + VOffset)^ = 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Var);
end;

function DoJmpRIfNot_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_Ptr(Code)^ do
    if (PUInt8(Ptr)^ = 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_Ptr);
end;

function DoJmpRIfNot_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_JmpR_PVar(Code)^ do
    if (PUInt8(PtrInt(PPointer(Frame + VOffset)^) + POffset)^ = 0) then
      Result := Code + Offset
    else
      Result := Code + SizeOf(TOC_JmpR_PVar);
end;

function DoEval_PtrD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_PtrL_PtrR(Code)^ do
    Proc(PtrD, PtrL, PtrR);
  Result := Code + SizeOf(TOC_Eval_PtrD_PtrL_PtrR);
end;

function DoEval_PtrD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_PtrL_VarR(Code)^ do
    Proc(PtrD, PtrL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_PtrD_PtrL_VarR);
end;

function DoEval_PtrD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_PtrL_PVarR(Code)^ do
    Proc(PtrD, PtrL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_PtrD_PtrL_PVarR);
end;

function DoEval_PtrD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_VarL_PtrR(Code)^ do
    Proc(PtrD, Frame + VOffsetL, PtrR);
  Result := Code + SizeOf(TOC_Eval_PtrD_VarL_PtrR);
end;

function DoEval_PtrD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_VarL_VarR(Code)^ do
    Proc(PtrD, Frame + VOffsetL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_PtrD_VarL_VarR);
end;

function DoEval_PtrD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_VarL_PVarR(Code)^ do
    Proc(PtrD, Frame + VOffsetL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_PtrD_VarL_PVarR);
end;

function DoEval_PtrD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_PVarL_PtrR(Code)^ do
    Proc(PtrD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), PtrR);
  Result := Code + SizeOf(TOC_Eval_PtrD_PVarL_PtrR);
end;

function DoEval_PtrD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_PVarL_VarR(Code)^ do
    Proc(PtrD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_PtrD_PVarL_VarR);
end;

function DoEval_PtrD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PtrD_PVarL_PVarR(Code)^ do
    Proc(PtrD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_PtrD_PVarL_PVarR);
end;

function DoEval_VarD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_PtrL_PtrR(Code)^ do
    Proc(Frame + VOffsetD, PtrL, PtrR);
  Result := Code + SizeOf(TOC_Eval_VarD_PtrL_PtrR);
end;

function DoEval_VarD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_PtrL_VarR(Code)^ do
    Proc(Frame + VOffsetD, PtrL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_VarD_PtrL_VarR);
end;

function DoEval_VarD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_PtrL_PVarR(Code)^ do
    Proc(Frame + VOffsetD, PtrL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_VarD_PtrL_PVarR);
end;

function DoEval_VarD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_VarL_PtrR(Code)^ do
    Proc(Frame + VOffsetD, Frame + VOffsetL, PtrR);
  Result := Code + SizeOf(TOC_Eval_VarD_VarL_PtrR);
end;

function DoEval_VarD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_VarL_VarR(Code)^ do
    Proc(Frame + VOffsetD, Frame + VOffsetL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_VarD_VarL_VarR);
end;

function DoEval_VarD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_VarL_PVarR(Code)^ do
    Proc(Frame + VOffsetD, Frame + VOffsetL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_VarD_VarL_PVarR);
end;

function DoEval_VarD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_PVarL_PtrR(Code)^ do
    Proc(Frame + VOffsetD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), PtrR);
  Result := Code + SizeOf(TOC_Eval_VarD_PVarL_PtrR);
end;

function DoEval_VarD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_PVarL_VarR(Code)^ do
    Proc(Frame + VOffsetD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_VarD_PVarL_VarR);
end;

function DoEval_VarD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_VarD_PVarL_PVarR(Code)^ do
    Proc(Frame + VOffsetD, Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_VarD_PVarL_PVarR);
end;

function DoEval_PVarD_PtrL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_PtrL_PtrR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), PtrL, PtrR);
  Result := Code + SizeOf(TOC_Eval_PVarD_PtrL_PtrR);
end;

function DoEval_PVarD_PtrL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_PtrL_VarR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), PtrL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_PVarD_PtrL_VarR);
end;

function DoEval_PVarD_PtrL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_PtrL_PVarR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), PtrL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_PVarD_PtrL_PVarR);
end;

function DoEval_PVarD_VarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_VarL_PtrR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), Frame + VOffsetL, PtrR);
  Result := Code + SizeOf(TOC_Eval_PVarD_VarL_PtrR);
end;

function DoEval_PVarD_VarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_VarL_VarR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), Frame + VOffsetL, Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_PVarD_VarL_VarR);
end;

function DoEval_PVarD_VarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_VarL_PVarR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), Frame + VOffsetL, Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_PVarD_VarL_PVarR);
end;

function DoEval_PVarD_PVarL_PtrR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_PVarL_PtrR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), PtrR);
  Result := Code + SizeOf(TOC_Eval_PVarD_PVarL_PtrR);
end;

function DoEval_PVarD_PVarL_VarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_PVarL_VarR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), Frame + VOffsetR);
  Result := Code + SizeOf(TOC_Eval_PVarD_PVarL_VarR);
end;

function DoEval_PVarD_PVarL_PVarR(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Eval_PVarD_PVarL_PVarR(Code)^ do
    Proc(Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD), Pointer(PtrInt(PPointer(Frame + VOffsetL)^) + POffsetL), Pointer(PtrInt(PPointer(Frame + VOffsetR)^) + POffsetR));
  Result := Code + SizeOf(TOC_Eval_PVarD_PVarL_PVarR);
end;

end.

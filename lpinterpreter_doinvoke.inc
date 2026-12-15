{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  All the invoke related handling functions.
}
{%MainUnit lpinterpreter.pas}

function TLapeCodeRunner.DoIncCall_Var(const Code: PByte): PByte;
begin
  with POC_Invoke_Var(Code)^ do
    Result := DoIncCall(Code, SizeOf(TOC_Invoke_Var), PCodePos(FFrame + VOffset)^, ParamSize, FFrame + AOffset);
end;

function TLapeCodeRunner.DoIncCall_PVar(const Code: PByte): PByte;
begin
  with POC_Invoke_PVar(Code)^ do
    Result := DoIncCall(Code, SizeOf(TOC_Invoke_PVar), PCodePos(PtrInt(PPointer(FFrame + VOffset)^) + POffset)^, ParamSize, FFrame + AOffset);
end;

function TLapeCodeRunner.DoIncCall_Ptr(const Code: PByte): PByte;
begin
  with POC_Invoke_Ptr(Code)^ do
    Result := DoIncCall(Code, SizeOf(TOC_Invoke_Ptr), PCodePos(Ptr)^, ParamSize, FFrame + AOffset);
end;

function DoInvokeImported_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var(Code)^ do
    TLapeImportedProc(PPointer(Frame + VOffset)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Invoke_Var);
end;

function DoInvokeImported_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar(Code)^ do
    TLapeImportedProc(PPointer(PtrInt(PPointer(Frame + VOffset)^) + POffset)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Invoke_PVar);
end;

function DoInvokeImported_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr(Code)^ do
    TLapeImportedProc(PPointer(Ptr)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Invoke_Ptr);
end;

function DoInvokeImported_Var_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Var(Code)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Invoke_Var_Var);
end;

function DoInvokeImported_Var_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_PVar(Code)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Invoke_Var_PVar);
end;

function DoInvokeImported_Var_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Ptr(Code)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Invoke_Var_Ptr);
end;

function DoInvokeImported_PVar_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Var(Code)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Invoke_PVar_Var);
end;

function DoInvokeImported_PVar_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_PVar(Code)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Invoke_PVar_PVar);
end;

function DoInvokeImported_PVar_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Ptr(Code)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Invoke_PVar_Ptr);
end;

function DoInvokeImported_Ptr_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Var(Code)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Invoke_Ptr_Var);
end;

function DoInvokeImported_Ptr_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_PVar(Code)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Invoke_Ptr_PVar);
end;

function DoInvokeImported_Ptr_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Ptr(Code)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Invoke_Ptr_Ptr);
end;

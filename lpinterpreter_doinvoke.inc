{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  All the invoke related handling functions.
}
{%MainUnit lpinterpreter.pas}

function TLapeCodeRunner.DoIncCall_Var(const Code: PByte): PByte;
begin
  with POC_Invoke_Var(PtrUInt(Code) + ocSize)^ do
    Result := DoIncCall(Code, SizeOf(TOC_Invoke_Var), PCodePos(FFrame + VOffset)^, ParamSize, FFrame + AOffset);
end;

function TLapeCodeRunner.DoIncCall_PVar(const Code: PByte): PByte;
begin
  with POC_Invoke_PVar(PtrUInt(Code) + ocSize)^ do
    Result := DoIncCall(Code, SizeOf(TOC_Invoke_PVar), PCodePos(PtrInt(PPointer(FFrame + VOffset)^) + POffset)^, ParamSize, FFrame + AOffset);
end;

function TLapeCodeRunner.DoIncCall_Ptr(const Code: PByte): PByte;
begin
  with POC_Invoke_Ptr(PtrUInt(Code) + ocSize)^ do
    Result := DoIncCall(Code, SizeOf(TOC_Invoke_Ptr), PCodePos(Ptr)^, ParamSize, FFrame + AOffset);
end;

function DoInvokeImported_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var(PtrUInt(Code) + ocSize)^ do
    TLapeImportedProc(PPointer(Frame + VOffset)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Invoke_Var) + ocSize;
end;

function DoInvokeImported_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar(PtrUInt(Code) + ocSize)^ do
    TLapeImportedProc(PPointer(PtrInt(PPointer(Frame + VOffset)^) + POffset)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Invoke_PVar) + ocSize;
end;

function DoInvokeImported_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr(PtrUInt(Code) + ocSize)^ do
    TLapeImportedProc(PPointer(Ptr)^)(PParamArray(Frame + AOffset));
  Result := Code + SizeOf(TOC_Invoke_Ptr) + ocSize;
end;

function DoInvokeImported_Var_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Var(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Invoke_Var_Var) + ocSize;
end;

function DoInvokeImported_Var_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_PVar(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Invoke_Var_PVar) + ocSize;
end;

function DoInvokeImported_Var_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Ptr(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(Frame + VOffsetS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Invoke_Var_Ptr) + ocSize;
end;

function DoInvokeImported_PVar_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Var(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Invoke_PVar_Var) + ocSize;
end;

function DoInvokeImported_PVar_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_PVar(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Invoke_PVar_PVar) + ocSize;
end;

function DoInvokeImported_PVar_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Ptr(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(PtrInt(PPointer(Frame + VOffsetS)^) + POffsetS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Invoke_PVar_Ptr) + ocSize;
end;

function DoInvokeImported_Ptr_Var(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Var(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), Frame + VOffsetD);
  Result := Code + SizeOf(TOC_Invoke_Ptr_Var) + ocSize;
end;

function DoInvokeImported_Ptr_PVar(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_PVar(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), Pointer(PtrInt(PPointer(Frame + VOffsetD)^) + POffsetD));
  Result := Code + SizeOf(TOC_Invoke_Ptr_PVar) + ocSize;
end;

function DoInvokeImported_Ptr_Ptr(const Frame, Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Ptr(PtrUInt(Code) + ocSize)^ do
    TLapeImportedFunc(PPointer(PtrS)^)(PParamArray(Frame + AOffset), PtrD);
  Result := Code + SizeOf(TOC_Invoke_Ptr_Ptr) + ocSize;
end;

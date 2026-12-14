{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  This include prints all the invoke related opcodes in the bytecode.
}
{%MainUnit lpdisassembler.pas}

procedure DoIncCall_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var(PtrUInt(Code) + ocSize)^ do
    _WriteLn('IncCall '+'VarStack[VarStackPos + '+IntToStr(VOffset)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var) + ocSize);
end;

procedure DoIncCall_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar(PtrUInt(Code) + ocSize)^ do
    _WriteLn('IncCall '+'(VarStack[VarStackPos + '+IntToStr(VOffset)+'] + '+IntToStr(POffset)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar) + ocSize);
end;

procedure DoIncCall_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr(PtrUInt(Code) + ocSize)^ do
    _WriteLn('IncCall '+IntToStr(Ptr)+' ($' + IntToHex(PCodePos(Ptr)^, 0) + ')'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr) + ocSize);
end;

procedure DoInvokeImported_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedProc '+'VarStack[VarStackPos + '+IntToStr(VOffset)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var) + ocSize);
end;

procedure DoInvokeImported_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedProc '+'(VarStack[VarStackPos + '+IntToStr(VOffset)+'] + '+IntToStr(POffset)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar) + ocSize);
end;

procedure DoInvokeImported_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedProc '+IntToStr(Ptr)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr) + ocSize);
end;

procedure DoInvokeImported_Var_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Var(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+'VarStack[VarStackPos + '+IntToStr(VOffsetS)+']'+' '+'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var_Var) + ocSize);
end;

procedure DoInvokeImported_Var_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_PVar(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+'VarStack[VarStackPos + '+IntToStr(VOffsetS)+']'+' '+'(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'] + '+IntToStr(POffsetD)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var_PVar) + ocSize);
end;

procedure DoInvokeImported_Var_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Ptr(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+'VarStack[VarStackPos + '+IntToStr(VOffsetS)+']'+' '+IntToStr(PtrD)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var_Ptr) + ocSize);
end;

procedure DoInvokeImported_PVar_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Var(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+'(VarStack[VarStackPos + '+IntToStr(VOffsetS)+'] + '+IntToStr(POffsetS)+')^'+' '+'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar_Var) + ocSize);
end;

procedure DoInvokeImported_PVar_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_PVar(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+'(VarStack[VarStackPos + '+IntToStr(VOffsetS)+'] + '+IntToStr(POffsetS)+')^'+' '+'(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'] + '+IntToStr(POffsetD)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar_PVar) + ocSize);
end;

procedure DoInvokeImported_PVar_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Ptr(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+'(VarStack[VarStackPos + '+IntToStr(VOffsetS)+'] + '+IntToStr(POffsetS)+')^'+' '+IntToStr(PtrD)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar_Ptr) + ocSize);
end;

procedure DoInvokeImported_Ptr_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Var(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+IntToStr(PtrS)+' '+'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr_Var) + ocSize);
end;

procedure DoInvokeImported_Ptr_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_PVar(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+IntToStr(PtrS)+' '+'(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'] + '+IntToStr(POffsetD)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr_PVar) + ocSize);
end;

procedure DoInvokeImported_Ptr_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Ptr(PtrUInt(Code) + ocSize)^ do
    _WriteLn('InvokeImportedFunc '+IntToStr(PtrS)+' '+IntToStr(PtrD)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr_Ptr) + ocSize);
end;

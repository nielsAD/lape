{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  This include prints all the invoke related opcodes in the bytecode.
}
{%MainUnit lpdisassembler.pas}

procedure DoIncCall_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var(Code)^ do
    _WriteLn('IncCall '+'VarStack[VarStackPos + '+IntToStr(VOffset)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var));
end;

procedure DoIncCall_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar(Code)^ do
    _WriteLn('IncCall '+'(VarStack[VarStackPos + '+IntToStr(VOffset)+'] + '+IntToStr(POffset)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar));
end;

procedure DoIncCall_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr(Code)^ do
    _WriteLn('IncCall '+IntToStr(Ptr)+' ($' + IntToHex(PCodePos(Ptr)^, 0) + ')'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr));
end;

procedure DoInvokeImported_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var(Code)^ do
    _WriteLn('InvokeImportedProc '+'VarStack[VarStackPos + '+IntToStr(VOffset)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var));
end;

procedure DoInvokeImported_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar(Code)^ do
    _WriteLn('InvokeImportedProc '+'(VarStack[VarStackPos + '+IntToStr(VOffset)+'] + '+IntToStr(POffset)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar));
end;

procedure DoInvokeImported_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr(Code)^ do
    _WriteLn('InvokeImportedProc '+IntToStr(Ptr)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr));
end;

procedure DoInvokeImported_Var_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Var(Code)^ do
    _WriteLn('InvokeImportedFunc '+'VarStack[VarStackPos + '+IntToStr(VOffsetS)+']'+' '+'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var_Var));
end;

procedure DoInvokeImported_Var_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_PVar(Code)^ do
    _WriteLn('InvokeImportedFunc '+'VarStack[VarStackPos + '+IntToStr(VOffsetS)+']'+' '+'(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'] + '+IntToStr(POffsetD)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var_PVar));
end;

procedure DoInvokeImported_Var_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Var_Ptr(Code)^ do
    _WriteLn('InvokeImportedFunc '+'VarStack[VarStackPos + '+IntToStr(VOffsetS)+']'+' '+IntToStr(PtrD)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Var_Ptr));
end;

procedure DoInvokeImported_PVar_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Var(Code)^ do
    _WriteLn('InvokeImportedFunc '+'(VarStack[VarStackPos + '+IntToStr(VOffsetS)+'] + '+IntToStr(POffsetS)+')^'+' '+'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar_Var));
end;

procedure DoInvokeImported_PVar_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_PVar(Code)^ do
    _WriteLn('InvokeImportedFunc '+'(VarStack[VarStackPos + '+IntToStr(VOffsetS)+'] + '+IntToStr(POffsetS)+')^'+' '+'(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'] + '+IntToStr(POffsetD)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar_PVar));
end;

procedure DoInvokeImported_PVar_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_PVar_Ptr(Code)^ do
    _WriteLn('InvokeImportedFunc '+'(VarStack[VarStackPos + '+IntToStr(VOffsetS)+'] + '+IntToStr(POffsetS)+')^'+' '+IntToStr(PtrD)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_PVar_Ptr));
end;

procedure DoInvokeImported_Ptr_Var; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Var(Code)^ do
    _WriteLn('InvokeImportedFunc '+IntToStr(PtrS)+' '+'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr_Var));
end;

procedure DoInvokeImported_Ptr_PVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_PVar(Code)^ do
    _WriteLn('InvokeImportedFunc '+IntToStr(PtrS)+' '+'(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'] + '+IntToStr(POffsetD)+')^'+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr_PVar));
end;

procedure DoInvokeImported_Ptr_Ptr; {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  with POC_Invoke_Ptr_Ptr(Code)^ do
    _WriteLn('InvokeImportedFunc '+IntToStr(PtrS)+' '+IntToStr(PtrD)+' '+IntToStr(ParamSize)+' Args[VarStackPos + '+IntToStr(AOffset)+']');
  Inc(Code, SizeOf(TOC_Invoke_Ptr_Ptr));
end;

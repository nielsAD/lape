{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Bytecode disassembler.
}
unit lpdisassembler;

{$I lape.inc}
{$IFNDEF FPC}
  {$UNDEF Lape_Inline}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  lptypes, lpvartypes, lpcodeemitter;

type
  TLapeDisassemblerPointerMap = {$IFDEF FPC}specialize{$ENDIF} TLapeStringMap<string>;

procedure DisassembleCode(Code: PByte; PointerNames: TLapeDisassemblerPointerMap; Emitter: TLapeCodeEmitterBase = nil); overload;
procedure DisassembleCode(Code: PByte; PointerNames: TLapeCompilerBase); overload;
procedure DisassembleCode(Code: PByte; PointerNames: array of TLapeDeclArray; Emitter: TLapeCodeEmitterBase = nil); overload;

implementation

uses
  lpmessages, lpinterpreter_types, lpeval, lputils;

procedure DisassembleCode(Code: PByte; PointerNames: TLapeDisassemblerPointerMap; Emitter: TLapeCodeEmitterBase);
var
  CodeBase: PByte;
  p: TDocPos;
  At: PDocPos;

  function IntToStr(i: Int64): string; overload;
  begin
    Result := SysUtils.IntToStr(i);
  end;

  function IntToStr(p: Pointer): string; overload;
  var s: string;
  begin
    if (p = nil) then
      Result := 'nil'
    else
    begin
      s := IntToHex(PtrUInt(p), 0);
      if (PointerNames <> nil) and PointerNames.ExistsKey(lpString(s)) then
        Result := PointerNames[lpString(s)]
      else
        Result := '$' + s;
    end;
  end;

  procedure _WriteLn(const s: string); overload;
  begin
    WriteLn('$', IntToHex(Code - CodeBase, 8), ' :: ', s);
  end;

  procedure _WriteLn(const s: string; const Args: array of const); overload;
  begin
    _WriteLn(Format(s, args));
  end;

  procedure DoInterpreterCall(const Name: string);
  begin
    with POC_InterpreterCall(Code)^ do
      _WriteLn('%s VarStack[VarStackPos + %d] VarStack[VarStackPos + %d]', [Name, VOffsetD, VOffsetS]);
    Inc(Code, SizeOf(TOC_InterpreterCall));
  end;

  procedure DoFrame; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    _WriteLn('Frame %d', [POC_Frame(Code)^.Size]);
    Inc(Code, SizeOf(TOC_Frame));
  end;

  procedure DoJmpVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_VarOperand(Code)^ do
      _WriteLn('JmpVar VarStack[VarStackPos + %d]', [VOffset]);
    Inc(Code, SizeOf(TOC_VarOperand));
  end;

  procedure DoHalt; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    _WriteLn('Halt');
    Inc(Code, SizeOf(TOC_None));
  end;

  procedure DoJmpSafeR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    _WriteLn('JmpSafeR $%x', [PtrInt(Code - CodeBase) + POC_JmpR(Code)^.Offset]);
    Inc(Code, SizeOf(TOC_JmpR));
  end;

  procedure DoIncTry; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    s: string;
  begin
    with POC_IncTry(Code)^ do
    begin
      s := 'IncTry';
      if (JmpExcept <> 0) then
        s := s + Format(' Except $%x', [PtrInt(Code - CodeBase) + JmpExcept]);
      if (JmpFinally <> 0) then
        s := s + Format(' Finally $%x', [PtrInt(Code - CodeBase) + JmpFinally]);
      _WriteLn(s + Format(' End $%x', [PtrInt(Code - CodeBase) + JmpEnd]));
    end;
    Inc(Code, SizeOf(TOC_IncTry));
  end;

  procedure DoEndTry; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    _WriteLn('EndTry');
    Inc(Code, SizeOf(TOC_None));
  end;

  procedure DoReRaiseException; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    _WriteLn('ReRaiseException');
    Inc(Code, SizeOf(TOC_None));
  end;

  procedure DoDecCall_EndTry; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    _WriteLn('DecCall_EndTry');
    Inc(Code, SizeOf(TOC_None));
  end;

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

  procedure DoEval__PtrD_PtrL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_PtrL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), IntToStr(PtrL), IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__PtrD_PtrL_PtrR));
  end;

  procedure DoEval__PtrD_PtrL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_PtrL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), IntToStr(PtrL), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__PtrD_PtrL_VarR));
  end;

  procedure DoEval__PtrD_PtrL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_PtrL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), IntToStr(PtrL), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__PtrD_PtrL_PVarR));
  end;

  procedure DoEval__PtrD_VarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_VarL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__PtrD_VarL_PtrR));
  end;

  procedure DoEval__PtrD_VarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_VarL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__PtrD_VarL_VarR));
  end;

  procedure DoEval__PtrD_VarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_VarL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__PtrD_VarL_PVarR));
  end;

  procedure DoEval__PtrD_PVarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_PVarL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__PtrD_PVarL_PtrR));
  end;

  procedure DoEval__PtrD_PVarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_PVarL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__PtrD_PVarL_VarR));
  end;

  procedure DoEval__PtrD_PVarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PtrD_PVarL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), IntToStr(PtrD), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__PtrD_PVarL_PVarR));
  end;

  procedure DoEval__VarD_PtrL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_PtrL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', IntToStr(PtrL), IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__VarD_PtrL_PtrR));
  end;

  procedure DoEval__VarD_PtrL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_PtrL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', IntToStr(PtrL), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__VarD_PtrL_VarR));
  end;

  procedure DoEval__VarD_PtrL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_PtrL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', IntToStr(PtrL), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__VarD_PtrL_PVarR));
  end;

  procedure DoEval__VarD_VarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_VarL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__VarD_VarL_PtrR));
  end;

  procedure DoEval__VarD_VarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_VarL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__VarD_VarL_VarR));
  end;

  procedure DoEval__VarD_VarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_VarL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__VarD_VarL_PVarR));
  end;

  procedure DoEval__VarD_PVarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_PVarL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__VarD_PVarL_PtrR));
  end;

  procedure DoEval__VarD_PVarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_PVarL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__VarD_PVarL_VarR));
  end;

  procedure DoEval__VarD_PVarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__VarD_PVarL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), 'VarStack[VarStackPos + '+IntToStr(VOffsetD)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__VarD_PVarL_PVarR));
  end;

  procedure DoEval__PVarD_PtrL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_PtrL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), IntToStr(PtrL), IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__PVarD_PtrL_PtrR));
  end;

  procedure DoEval__PVarD_PtrL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_PtrL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), IntToStr(PtrL), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__PVarD_PtrL_VarR));
  end;

  procedure DoEval__PVarD_PtrL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_PtrL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), IntToStr(PtrL), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__PVarD_PtrL_PVarR));
  end;

  procedure DoEval__PVarD_VarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_VarL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__PVarD_VarL_PtrR));
  end;

  procedure DoEval__PVarD_VarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_VarL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__PVarD_VarL_VarR));
  end;

  procedure DoEval__PVarD_VarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_VarL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetL)+']', '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__PVarD_VarL_PVarR));
  end;

  procedure DoEval__PVarD_PVarL_PtrR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_PVarL_PtrR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), IntToStr(PtrR)]);
    Inc(Code, SizeOf(TOC_Eval__PVarD_PVarL_PtrR));
  end;

  procedure DoEval__PVarD_PVarL_VarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_PVarL_VarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), 'VarStack[VarStackPos + '+IntToStr(VOffsetR)+']']);
    Inc(Code, SizeOf(TOC_Eval__PVarD_PVarL_VarR));
  end;

  procedure DoEval__PVarD_PVarL_PVarR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    with POC_Eval__PVarD_PVarL_PVarR(Code)^ do
      _WriteLn('Eval %s %s %s %s', [IntToStr(Pointer({$IFNDEF FPC}@{$ENDIF}Proc)), '(VarStack[VarStackPos + '+IntToStr(VOffsetD)+'])^ + '+IntToStr(PDestOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetL)+'])^ + '+IntToStr(PLeftOffset), '(VarStack[VarStackPos + '+IntToStr(VOffsetR)+'])^ + '+IntToStr(PRightOffset)]);
    Inc(Code, SizeOf(TOC_Eval__PVarD_PVarL_PVarR));
  end;

begin
  CodeBase := Code;

  p.Line := 0;
  p.Col := 0;

  try
    while True do
    begin
      At := nil;
      if (Emitter <> nil) then
        At := Emitter.DocPosAt(Code - CodeBase);
      if (At <> nil) then
      with At^ do
        if (p.FileName <> FileName) or (p.Line <> Line) or (p.Col <> Col) then
        begin
          p.FileName := FileName;
          p.Line := Line;
          p.Col := Col;
          _WriteLn('--> File "'+string(FileName)+'", Line '+IntToStr(Line)+', Col '+IntToStr(Col));
        end;
      case opCodeP(Code)^ of
        ocNone: Break;
        ocExceptionMessage: DoInterpreterCall('ExceptionMessage');
        ocExceptionLocation: DoInterpreterCall('ExceptionLocation');
        ocCallerAddress: DoInterpreterCall('CallerAddress');
        ocIsScriptMethod: DoInterpreterCall('IsScriptMethod');
        ocScriptMethodName: DoInterpreterCall('ScriptMethodName');
        ocCallStack: DoInterpreterCall('CallStack');
        ocFrame: DoFrame();
        ocJmpVar: DoJmpVar();
        ocHalt: DoHalt();
        ocJmpSafeR: DoJmpSafeR();

        ocIncTry: DoIncTry();
        ocEndTry: DoEndTry();
        ocReRaiseException: DoReRaiseException();

        ocDecCall_EndTry: DoDecCall_EndTry();

        ocIncCall_Var: DoIncCall_Var();
        ocIncCall_PVar: DoIncCall_PVar();
        ocIncCall_Ptr: DoIncCall_Ptr();

        ocInvokeImported_Var: DoInvokeImported_Var();
        ocInvokeImported_PVar: DoInvokeImported_PVar();
        ocInvokeImported_Ptr: DoInvokeImported_Ptr();

        ocInvokeImported_Var_Var: DoInvokeImported_Var_Var();
        ocInvokeImported_Var_PVar: DoInvokeImported_Var_PVar();
        ocInvokeImported_Var_Ptr: DoInvokeImported_Var_Ptr();

        ocInvokeImported_PVar_Var: DoInvokeImported_PVar_Var();
        ocInvokeImported_PVar_PVar: DoInvokeImported_PVar_PVar();
        ocInvokeImported_PVar_Ptr: DoInvokeImported_PVar_Ptr();

        ocInvokeImported_Ptr_Var: DoInvokeImported_Ptr_Var();
        ocInvokeImported_Ptr_PVar: DoInvokeImported_Ptr_PVar();
        ocInvokeImported_Ptr_Ptr: DoInvokeImported_Ptr_Ptr();
        ocJmpR: DoJmpR();

        //jump relative if
        ocJmpRIf_Var: DoJmpRIf_Var();
        ocJmpRIf_Ptr: DoJmpRIf_Ptr();
        ocJmpRIf_PVar: DoJmpRIf_PVar();

        //jump relative if not
        ocJmpRIfNot_Var: DoJmpRIfNot_Var();
        ocJmpRIfNot_Ptr: DoJmpRIfNot_Ptr();
        ocJmpRIfNot_PVar: DoJmpRIfNot_PVar();
        ocEval_PtrD_PtrL_PtrR: DoEval__PtrD_PtrL_PtrR();
        ocEval_PtrD_PtrL_VarR: DoEval__PtrD_PtrL_VarR();
        ocEval_PtrD_PtrL_PVarR: DoEval__PtrD_PtrL_PVarR();
        ocEval_PtrD_VarL_PtrR: DoEval__PtrD_VarL_PtrR();
        ocEval_PtrD_VarL_VarR: DoEval__PtrD_VarL_VarR();
        ocEval_PtrD_VarL_PVarR: DoEval__PtrD_VarL_PVarR();
        ocEval_PtrD_PVarL_PtrR: DoEval__PtrD_PVarL_PtrR();
        ocEval_PtrD_PVarL_VarR: DoEval__PtrD_PVarL_VarR();
        ocEval_PtrD_PVarL_PVarR: DoEval__PtrD_PVarL_PVarR();
        ocEval_VarD_PtrL_PtrR: DoEval__VarD_PtrL_PtrR();
        ocEval_VarD_PtrL_VarR: DoEval__VarD_PtrL_VarR();
        ocEval_VarD_PtrL_PVarR: DoEval__VarD_PtrL_PVarR();
        ocEval_VarD_VarL_PtrR: DoEval__VarD_VarL_PtrR();
        ocEval_VarD_VarL_VarR: DoEval__VarD_VarL_VarR();
        ocEval_VarD_VarL_PVarR: DoEval__VarD_VarL_PVarR();
        ocEval_VarD_PVarL_PtrR: DoEval__VarD_PVarL_PtrR();
        ocEval_VarD_PVarL_VarR: DoEval__VarD_PVarL_VarR();
        ocEval_VarD_PVarL_PVarR: DoEval__VarD_PVarL_PVarR();
        ocEval_PVarD_PtrL_PtrR: DoEval__PVarD_PtrL_PtrR();
        ocEval_PVarD_PtrL_VarR: DoEval__PVarD_PtrL_VarR();
        ocEval_PVarD_PtrL_PVarR: DoEval__PVarD_PtrL_PVarR();
        ocEval_PVarD_VarL_PtrR: DoEval__PVarD_VarL_PtrR();
        ocEval_PVarD_VarL_VarR: DoEval__PVarD_VarL_VarR();
        ocEval_PVarD_VarL_PVarR: DoEval__PVarD_VarL_PVarR();
        ocEval_PVarD_PVarL_PtrR: DoEval__PVarD_PVarL_PtrR();
        ocEval_PVarD_PVarL_VarR: DoEval__PVarD_PVarL_VarR();
        ocEval_PVarD_PVarL_PVarR: DoEval__PVarD_PVarL_PVarR();

        else
          LapeException(lpeUnknownOC);
      end;
    end;
  except
    on E: Exception do
      if (Emitter <> nil) and (Emitter.DocPosAt(Code - CodeBase) <> nil) then
        LapeExceptionFmt(lpeRuntime, [E.Message], Emitter.DocPosAt(Code - CodeBase)^)
      else
        LapeExceptionFmt(lpeRuntime, [E.Message]);
  end;
end;

procedure Disassemble__EvalProcs(pMap: TLapeDisassemblerPointerMap);
var
  op: EOperator;
  t1, t2: ELapeBaseType;
  proc: TLapeEvalProc;
begin
  Assert(pMap <> nil);
  for op := Low(EOperator) to High(EOperator) do
  begin
    if (op_name[op] = '') then
      Continue;

    for t1 := High(ELapeBaseType) downto Low(ELapeBaseType)  do
      for t2 := High(ELapeBaseType) downto Low(ELapeBaseType) do
      begin
        proc := getEvalProc(op, t1, t2);
        if ValidEvalFunction(proc) then
          if (t1 = ltUnknown) then
            pMap[lpString(IntToHex(PtrUInt({$IFNDEF FPC}@{$ENDIF}proc), 0))] := 'lpe'+string(op_name[op])
          else if (t2 = ltUnknown) then
            pMap[lpString(IntToHex(PtrUInt({$IFNDEF FPC}@{$ENDIF}proc), 0))] := 'lpe'+string(LapeTypeToString(t1))+'_'+string(op_name[op])
          else
            pMap[lpString(IntToHex(PtrUInt({$IFNDEF FPC}@{$ENDIF}proc), 0))] := 'lpe'+string(LapeTypeToString(t1))+'_'+string(op_name[op]+'_'+LapeTypeToString(t2));
      end;
  end;
end;

procedure Disassemble__PointerMap(v: TLapeGlobalVar; AName: lpString; Compiler: TLapeCompilerBase; var Arg);
begin
  if (AName = '') then
    TLapeDisassemblerPointerMap(Arg)[lpString(IntToHex(PtrUInt(v.Ptr), 0))] := string(v.AsString)
  else
    TLapeDisassemblerPointerMap(Arg)[lpString(IntToHex(PtrUInt(v.Ptr), 0))] := string(AName);
end;

procedure DisassembleCode(Code: PByte; PointerNames: TLapeCompilerBase);
var
  pMap: TLapeDisassemblerPointerMap;
begin
  pMap := TLapeDisassemblerPointerMap.Create('', dupIgnore, True);
  try
    Disassemble__EvalProcs(pMap);
    TraverseGlobals(PointerNames, @Disassemble__PointerMap, pMap);
    DisassembleCode(Code, pMap, PointerNames.Emitter);
  finally
    pMap.Free();
  end;
end;

procedure DisassembleCode(Code: PByte; PointerNames: array of TLapeDeclArray; Emitter: TLapeCodeEmitterBase);
var
  pMap: TLapeDisassemblerPointerMap;
  i,j: Integer;
begin
  pMap := TLapeDisassemblerPointerMap.Create('', dupIgnore, True);
  try
    Disassemble__EvalProcs(pMap);

    for i := 0 to High(PointerNames) do
      for j := 0 to High(PointerNames[i]) do
        if (PointerNames[i][j].Name = '') and (PointerNames[i][j] is TLapeGlobalVar) then
          pMap[lpString(IntToHex(PtrUInt(TLapeGlobalVar(PointerNames[i][j]).Ptr), 0))] := string(TLapeGlobalVar(PointerNames[i][j]).AsString)
        else if (PointerNames[i][j] is TLapeGlobalVar) then
          pMap[lpString(IntToHex(PtrUInt(TLapeGlobalVar(PointerNames[i][j]).Ptr), 0))] := string(PointerNames[i][j].Name)
        else
          pMap[lpString(IntToHex(PtrUInt(PointerNames[i][j]), 0))] := string(PointerNames[i][j].Name);

    DisassembleCode(Code, pMap, Emitter);
  finally
    pMap.Free();
  end;
end;

end.


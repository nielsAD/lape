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
  lptypes, lpvartypes;

// Compiler's code method by method: each method's name, then a line per instruction with its code offset, its name and
// its operands, lined up past the method's longest name. A global shows as its name, a constant as its value, and an
// eval as its operation (Int32 + Int32). The listing goes to Output, or to stdout when Output is nil.
procedure DisassembleCode(Compiler: TLapeCompilerBase; Output: TStrings = nil);

implementation

uses
  lpmessages, lpinterpreter_types, lpeval, lpeval_extra;

type
  TPointerName = record
    Ptr: Pointer;
    Name: string;
  end;
  TPointerNames = array of TPointerName;

var
  // Each eval function's name. Made on the first DisassembleCode, as it doesn't change.
  EvalNames: TPointerNames = nil;

procedure AddName(var Names: TPointerNames; Ptr: Pointer; const Name: string);
begin
  SetLength(Names, Length(Names) + 1);
  Names[High(Names)].Ptr := Ptr;
  Names[High(Names)].Name := Name;
end;

// The first name given for Ptr.
function FindName(const Names: TPointerNames; Ptr: Pointer; out Name: string): Boolean;
var
  i: Integer;
begin
  for i := 0 to High(Names) do
    if (Names[i].Ptr = Ptr) then
    begin
      Name := Names[i].Name;
      Exit(True);
    end;
  Result := False;
end;

procedure AddEvalNames;
var
  op: EOperator;
  t1, t2: ELapeBaseType;
  proc: TLapeEvalProc;
  Size: Integer;

  procedure AddProc(Proc: TLapeEvalProc; const Name: string);
  begin
    if ValidEvalFunction(Proc) then
      AddName(EvalNames, Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Name);
  end;

begin
  for op := Low(EOperator) to High(EOperator) do
  begin
    if (op_str[op] = '') then
      Continue;

    // The first name added wins. One function for any type (@, ^) is named by its operator alone, and one shared by
    // pointer-sized types (Pointer, DynArray, ImportedMethod) after Pointer.
    AddProc(getEvalProc(op, ltUnknown, ltUnknown), string(op_str[op]));
    AddProc(getEvalProc(op, ltPointer, ltPointer), 'Pointer ' + string(op_str[op]) + ' Pointer');

    for t1 := High(ELapeBaseType) downto Low(ELapeBaseType)  do
      for t2 := High(ELapeBaseType) downto Low(ELapeBaseType) do
      begin
        proc := getEvalProc(op, t1, t2);
        if (t1 = ltUnknown) then
          AddProc(proc, string(op_str[op]))
        else if (t2 = ltUnknown) and (op = op_Deref) then
          AddProc(proc, string(LapeTypeToString(t1)) + '^')
        else if (t2 = ltUnknown) and (op_str[op][1] in ['a'..'z']) then
          AddProc(proc, string(op_str[op]) + ' ' + string(LapeTypeToString(t1)))
        else if (t2 = ltUnknown) then
          AddProc(proc, string(op_str[op]) + string(LapeTypeToString(t1)))
        else
          AddProc(proc, string(LapeTypeToString(t1)) + ' ' + string(op_str[op]) + ' ' + string(LapeTypeToString(t2)));
      end;
  end;

  // The ones lpeval_extra gives, which getEvalProc doesn't
  for t1 := Low(LapeIntegerTypeRange) to High(LapeIntegerTypeRange) do
  begin
    AddProc(getEvalProc_DynArrayRangeCheck(t1), 'RangeCheck(DynArray, ' + string(LapeTypeToString(t1)) + ')');
    for Size in LapePointerIndexEvalSizes do
      AddProc(getEvalProc_PointerIndex(Size, t1), 'Pointer + ' + IntToStr(Size) + '*' + string(LapeTypeToString(t1)));
    AddProc(getEvalProc_RangeCheck(t1), 'RangeCheck(Low, ' + string(LapeTypeToString(t1)) + ', High)');
    AddProc(getEvalProc_StringIndex(ltAnsiString, False, t1), 'AnsiString[' + string(LapeTypeToString(t1)) + ']');
    AddProc(getEvalProc_StringIndex(ltAnsiString, True, t1), 'Unique AnsiString[' + string(LapeTypeToString(t1)) + ']');
    AddProc(getEvalProc_StringIndex(ltUnicodeString, False, t1), 'UnicodeString[' + string(LapeTypeToString(t1)) + ']');
    AddProc(getEvalProc_StringIndex(ltUnicodeString, True, t1), 'Unique UnicodeString[' + string(LapeTypeToString(t1)) + ']');
    AddProc(getEvalProc_StringIndex(ltWideString, False, t1), 'WideString[' + string(LapeTypeToString(t1)) + ']');
    for Size in LapeDynArrayIndexEvalSizes do
      AddProc(getEvalProc_DynArrayIndex(Size, t1), 'DynArray[' + IntToStr(Size) + '*' + string(LapeTypeToString(t1)) + ']');
    for Size in LapeIncDecEvalSizes do
    begin
      AddProc(getEvalProc_Inc(Size, t1), 'Inc(' + IntToStr(Size) + ' bytes, ' + string(LapeTypeToString(t1)) + ')');
      AddProc(getEvalProc_Dec(Size, t1), 'Dec(' + IntToStr(Size) + ' bytes, ' + string(LapeTypeToString(t1)) + ')');
    end;
  end;
end;

procedure DisassembleCode(Compiler: TLapeCompilerBase; Output: TStrings);
var
  // The compiler's globals: a named one by its name, a constant by its value.
  Names: TPointerNames;
  Code, CodeBase: PByte;
  Name, Ops: string;
  Size: Integer;
  // The current method's lines, written out by FlushBlock with the operands lined up past its longest name.
  BlockLoc, BlockName, BlockOps: array of string;
  BlockCount: Integer;
  Written: Boolean;

  procedure Emit(const s: string);
  begin
    if (Output <> nil) then
      Output.Add(s)
    else
      WriteLn(s);
    Written := True;
  end;

  procedure FlushBlock;
  var
    i, Width: Integer;
  begin
    Width := 0;
    for i := 0 to BlockCount - 1 do
      if (Length(BlockName[i]) > Width) then
        Width := Length(BlockName[i]);
    for i := 0 to BlockCount - 1 do
      Emit(TrimRight(Format('%6s  %s', [BlockLoc[i], BlockName[i] + StringOfChar(' ', Width - Length(BlockName[i]) + 5) + BlockOps[i]])));
    BlockCount := 0;
  end;

  procedure AddLine(Pos: Integer);
  begin
    if (BlockCount = Length(BlockLoc)) then
    begin
      SetLength(BlockLoc, BlockCount * 2 + 16);
      SetLength(BlockName, Length(BlockLoc));
      SetLength(BlockOps, Length(BlockLoc));
    end;
    BlockLoc[BlockCount] := '$' + IntToHex(Pos, 4);
    BlockName[BlockCount] := Name;
    BlockOps[BlockCount] := Ops;
    Inc(BlockCount);
  end;

  // A Frame instruction starts the main block or a method: the lines so far are written, then its name.
  procedure StartBlock(Pos: Integer);
  var
    Header: string;
  begin
    FlushBlock();
    Header := string(Compiler.Emitter.NameAt(Pos));
    if (Header = '') and (Pos = 0) then
      Header := 'main block'
    else if (Header = '') then
      Header := 'block at $' + IntToHex(Pos, 4);
    if Written then
      Emit('');
    Emit(Header);
  end;

  function IntToStr(i: Int64): string; overload;
  begin
    Result := SysUtils.IntToStr(i);
  end;

  // A global's name, or else its address. Empty for nil, so the operand is left out.
  function PtrName(p: Pointer): string;
  begin
    if (p = nil) then
      Exit('');
    if (not FindName(Names, p, Result)) then
      Result := '$' + IntToHex(PtrUInt(p), 0);
  end;

  function Frame(VOffset: TFrameOffset): string;
  begin
    Result := 'Frame[' + IntToStr(VOffset) + ']';
  end;

  // A value reached through the pointer in Frame[VOffset].
  function PFrame(VOffset: TFrameOffset; POffset: TPointerOffset): string;
  begin
    Result := Frame(VOffset) + '^';
    if (POffset <> 0) then
      Result := Result + '+' + IntToStr(POffset);
  end;

  // A jump's target, as an offset in the code.
  function Target(Jmp: TCodeOffset): string;
  begin
    Result := '$' + IntToHex(PtrInt(Code - CodeBase) + Jmp, 4);
  end;

  // Adds an operand, named by Prefix (dest=). An empty Value is left out.
  procedure Add(const Prefix, Value: string);
  begin
    if (Value = '') then
      Exit;
    if (Ops <> '') then
      Ops := Ops + ' ';
    Ops := Ops + Prefix + Value;
  end;

  procedure DoInterpreterCall(const AName: string);
  begin
    Name := AName;
    with POC_InterpreterCall(Code)^ do
    begin
      Add('dest=', Frame(VOffsetD));
      Add('param=', Frame(VOffsetS));
    end;
    Size := SizeOf(TOC_InterpreterCall);
  end;

  procedure DoCall(const AName, Method, Result: string; ParamSize: TParamSize; AOffset: TFrameOffset; ASize: Integer);
  begin
    Name := AName;
    Add('method=', Method);
    Add('result=', Result);
    Add('paramsize=', IntToStr(ParamSize));
    Add('args=', Frame(AOffset));
    Size := ASize;
  end;

  procedure DoJmpIf(const AName, Cond: string; Jmp: TCodeOffset; ASize: Integer);
  begin
    Name := AName;
    Add('cond=', Cond);
    Add('', Target(Jmp));
    Size := ASize;
  end;

  // An Eval is named after its operation (Int32 + Int32).
  procedure DoEval(Proc: Pointer; const Dest, Left, Right: string; ASize: Integer);
  begin
    if (not FindName(EvalNames, Proc, Name)) then
    begin
      Add('proc=', PtrName(Proc));
      Name := 'Eval';
    end;
    Add('dest=', Dest);
    Add('left=', Left);
    Add('right=', Right);
    Size := ASize;
  end;

  procedure AddNames(const Decls: TLapeDeclArray);
  var
    i: Integer;
  begin
    for i := 0 to High(Decls) do
      if (Decls[i].Name = '') then
        AddName(Names, TLapeGlobalVar(Decls[i]).Ptr, string(TLapeGlobalVar(Decls[i]).AsString))
      else
        AddName(Names, TLapeGlobalVar(Decls[i]).Ptr, string(Decls[i].Name));
  end;

begin
  if (EvalNames = nil) then
    AddEvalNames();

  Code := Compiler.Emitter.Code;
  CodeBase := Code;
  BlockCount := 0;
  Written := False;

  Names := nil;
  AddNames(Compiler.ManagedDeclarations.GetByClass(TLapeGlobalVar, bTrue));
  AddNames(Compiler.GlobalDeclarations.GetByClass(TLapeGlobalVar, bTrue));

  try
    while True do
    begin
      if (POpCode(Code)^ = ocFrame) then
        StartBlock(Code - CodeBase);

      Name := '';
      Ops := '';
      Size := SizeOf(TOC_None);
      case POpCode(Code)^ of
        ocNone:
          begin
            Name := 'End';
            AddLine(Code - CodeBase);
            Break;
          end;
        ocExceptionMessage:
          DoInterpreterCall('ExceptionMessage');
        ocExceptionLocation:
          DoInterpreterCall('ExceptionLocation');
        ocCallerAddress:
          DoInterpreterCall('CallerAddress');
        ocIsScriptMethod:
          DoInterpreterCall('IsScriptMethod');
        ocScriptMethodName:
          DoInterpreterCall('ScriptMethodName');
        ocCallStack:
          DoInterpreterCall('CallStack');
        ocFrame:
          begin
            Name := 'Frame';
            with POC_Frame(Code)^ do
            begin
              Add('size=', IntToStr(Size));
              if (JmpFinally <> 0) then
              begin
                Add('finally=', Target(JmpFinally));
                Add('end=', Target(JmpEnd));
              end;
            end;
            Size := SizeOf(TOC_Frame);
          end;
        ocJmpVar:
          begin
            Name := 'JmpVar';
            Add('target=', Frame(POC_JmpVar(Code)^.VOffset));
            Size := SizeOf(TOC_JmpVar);
          end;
        ocHalt:
          Name := 'Halt';
        ocJmpSafeR:
          begin
            Name := 'JmpSafeR';
            Add('', Target(POC_JmpR(Code)^.Offset));
            Size := SizeOf(TOC_JmpR);
          end;

        ocEnterTry:
          with POC_EnterTry(Code)^ do
          begin
            Name := 'EnterTry';
            if (JmpExcept <> 0) then
              Add('except=', Target(JmpExcept));
            if (JmpFinally <> 0) then
              Add('finally=', Target(JmpFinally));
            Add('end=', Target(JmpEnd));
            Size := SizeOf(TOC_EnterTry);
          end;
        ocEndExcept:
          Name := 'EndExcept';
        ocEndTry:
          Name := 'EndTry';
        ocReRaiseException:
          Name := 'ReRaiseException';
        ocReturn:
          Name := 'Return';
        ocReturnNoTry:
          Name := 'ReturnNoTry';

        ocCallScript_Var:
          with POC_Call_Var(Code)^ do
            DoCall('CallScript', Frame(VOffset), '', ParamSize, AOffset, SizeOf(TOC_Call_Var));
        ocCallScript_PVar:
          with POC_Call_PVar(Code)^ do
            DoCall('CallScript', PFrame(VOffset, POffset), '', ParamSize, AOffset, SizeOf(TOC_Call_PVar));
        ocCallScript_Ptr:
          with POC_Call_Ptr(Code)^ do
            DoCall('CallScript', string(Compiler.Emitter.NameAt(PCodePos(Ptr)^)) + ' ($' + IntToHex(PCodePos(Ptr)^, 4) + ')', '', ParamSize,
              AOffset, SizeOf(TOC_Call_Ptr));

        ocCallImported_Var:
          with POC_Call_Var(Code)^ do
            DoCall('CallImportedProc', Frame(VOffset), '', ParamSize, AOffset, SizeOf(TOC_Call_Var));
        ocCallImported_PVar:
          with POC_Call_PVar(Code)^ do
            DoCall('CallImportedProc', PFrame(VOffset, POffset), '', ParamSize, AOffset, SizeOf(TOC_Call_PVar));
        ocCallImported_Ptr:
          with POC_Call_Ptr(Code)^ do
            DoCall('CallImportedProc', PtrName(Ptr), '', ParamSize, AOffset, SizeOf(TOC_Call_Ptr));

        ocCallImported_Var_Var:
          with POC_Call_Var_Var(Code)^ do
            DoCall('CallImportedFunc', Frame(VOffsetS), Frame(VOffsetD), ParamSize, AOffset, SizeOf(TOC_Call_Var_Var));
        ocCallImported_Var_PVar:
          with POC_Call_Var_PVar(Code)^ do
            DoCall('CallImportedFunc', Frame(VOffsetS), PFrame(VOffsetD, POffsetD), ParamSize, AOffset, SizeOf(TOC_Call_Var_PVar));
        ocCallImported_Var_Ptr:
          with POC_Call_Var_Ptr(Code)^ do
            DoCall('CallImportedFunc', Frame(VOffsetS), PtrName(PtrD), ParamSize, AOffset, SizeOf(TOC_Call_Var_Ptr));
        ocCallImported_PVar_Var:
          with POC_Call_PVar_Var(Code)^ do
            DoCall('CallImportedFunc', PFrame(VOffsetS, POffsetS), Frame(VOffsetD), ParamSize, AOffset, SizeOf(TOC_Call_PVar_Var));
        ocCallImported_PVar_PVar:
          with POC_Call_PVar_PVar(Code)^ do
            DoCall('CallImportedFunc', PFrame(VOffsetS, POffsetS), PFrame(VOffsetD, POffsetD), ParamSize, AOffset, SizeOf(TOC_Call_PVar_PVar));
        ocCallImported_PVar_Ptr:
          with POC_Call_PVar_Ptr(Code)^ do
            DoCall('CallImportedFunc', PFrame(VOffsetS, POffsetS), PtrName(PtrD), ParamSize, AOffset, SizeOf(TOC_Call_PVar_Ptr));
        ocCallImported_Ptr_Var:
          with POC_Call_Ptr_Var(Code)^ do
            DoCall('CallImportedFunc', PtrName(PtrS), Frame(VOffsetD), ParamSize, AOffset, SizeOf(TOC_Call_Ptr_Var));
        ocCallImported_Ptr_PVar:
          with POC_Call_Ptr_PVar(Code)^ do
            DoCall('CallImportedFunc', PtrName(PtrS), PFrame(VOffsetD, POffsetD), ParamSize, AOffset, SizeOf(TOC_Call_Ptr_PVar));
        ocCallImported_Ptr_Ptr:
          with POC_Call_Ptr_Ptr(Code)^ do
            DoCall('CallImportedFunc', PtrName(PtrS), PtrName(PtrD), ParamSize, AOffset, SizeOf(TOC_Call_Ptr_Ptr));

        ocJmpR:
          begin
            Name := 'JumpToRelative';
            Add('', Target(POC_JmpR(Code)^.Offset));
            Size := SizeOf(TOC_JmpR);
          end;
        ocJmpRIf_Var:
          with POC_JmpR_Var(Code)^ do
            DoJmpIf('JumpToRelativeIf', Frame(VOffset), Offset, SizeOf(TOC_JmpR_Var));
        ocJmpRIf_Ptr:
          with POC_JmpR_Ptr(Code)^ do
            DoJmpIf('JumpToRelativeIf', PtrName(Ptr), Offset, SizeOf(TOC_JmpR_Ptr));
        ocJmpRIf_PVar:
          with POC_JmpR_PVar(Code)^ do
            DoJmpIf('JumpToRelativeIf', PFrame(VOffset, POffset), Offset, SizeOf(TOC_JmpR_PVar));
        ocJmpRIfNot_Var:
          with POC_JmpR_Var(Code)^ do
            DoJmpIf('JumpToRelativeIfNot', Frame(VOffset), Offset, SizeOf(TOC_JmpR_Var));
        ocJmpRIfNot_Ptr:
          with POC_JmpR_Ptr(Code)^ do
            DoJmpIf('JumpToRelativeIfNot', PtrName(Ptr), Offset, SizeOf(TOC_JmpR_Ptr));
        ocJmpRIfNot_PVar:
          with POC_JmpR_PVar(Code)^ do
            DoJmpIf('JumpToRelativeIfNot', PFrame(VOffset, POffset), Offset, SizeOf(TOC_JmpR_PVar));

        ocEval_PtrD_PtrL_PtrR:
          with POC_Eval_PtrD_PtrL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), PtrName(PtrL), PtrName(PtrR), SizeOf(TOC_Eval_PtrD_PtrL_PtrR));
        ocEval_PtrD_PtrL_VarR:
          with POC_Eval_PtrD_PtrL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), PtrName(PtrL), Frame(VOffsetR), SizeOf(TOC_Eval_PtrD_PtrL_VarR));
        ocEval_PtrD_PtrL_PVarR:
          with POC_Eval_PtrD_PtrL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), PtrName(PtrL), PFrame(VOffsetR, POffsetR), SizeOf(TOC_Eval_PtrD_PtrL_PVarR));
        ocEval_PtrD_VarL_PtrR:
          with POC_Eval_PtrD_VarL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), Frame(VOffsetL), PtrName(PtrR), SizeOf(TOC_Eval_PtrD_VarL_PtrR));
        ocEval_PtrD_VarL_VarR:
          with POC_Eval_PtrD_VarL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), Frame(VOffsetL), Frame(VOffsetR), SizeOf(TOC_Eval_PtrD_VarL_VarR));
        ocEval_PtrD_VarL_PVarR:
          with POC_Eval_PtrD_VarL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), Frame(VOffsetL), PFrame(VOffsetR, POffsetR), SizeOf(TOC_Eval_PtrD_VarL_PVarR));
        ocEval_PtrD_PVarL_PtrR:
          with POC_Eval_PtrD_PVarL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), PFrame(VOffsetL, POffsetL), PtrName(PtrR), SizeOf(TOC_Eval_PtrD_PVarL_PtrR));
        ocEval_PtrD_PVarL_VarR:
          with POC_Eval_PtrD_PVarL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), PFrame(VOffsetL, POffsetL), Frame(VOffsetR), SizeOf(TOC_Eval_PtrD_PVarL_VarR));
        ocEval_PtrD_PVarL_PVarR:
          with POC_Eval_PtrD_PVarL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PtrName(PtrD), PFrame(VOffsetL, POffsetL), PFrame(VOffsetR, POffsetR),
              SizeOf(TOC_Eval_PtrD_PVarL_PVarR));
        ocEval_VarD_PtrL_PtrR:
          with POC_Eval_VarD_PtrL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), PtrName(PtrL), PtrName(PtrR), SizeOf(TOC_Eval_VarD_PtrL_PtrR));
        ocEval_VarD_PtrL_VarR:
          with POC_Eval_VarD_PtrL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), PtrName(PtrL), Frame(VOffsetR), SizeOf(TOC_Eval_VarD_PtrL_VarR));
        ocEval_VarD_PtrL_PVarR:
          with POC_Eval_VarD_PtrL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), PtrName(PtrL), PFrame(VOffsetR, POffsetR), SizeOf(TOC_Eval_VarD_PtrL_PVarR));
        ocEval_VarD_VarL_PtrR:
          with POC_Eval_VarD_VarL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), Frame(VOffsetL), PtrName(PtrR), SizeOf(TOC_Eval_VarD_VarL_PtrR));
        ocEval_VarD_VarL_VarR:
          with POC_Eval_VarD_VarL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), Frame(VOffsetL), Frame(VOffsetR), SizeOf(TOC_Eval_VarD_VarL_VarR));
        ocEval_VarD_VarL_PVarR:
          with POC_Eval_VarD_VarL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), Frame(VOffsetL), PFrame(VOffsetR, POffsetR), SizeOf(TOC_Eval_VarD_VarL_PVarR));
        ocEval_VarD_PVarL_PtrR:
          with POC_Eval_VarD_PVarL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), PFrame(VOffsetL, POffsetL), PtrName(PtrR), SizeOf(TOC_Eval_VarD_PVarL_PtrR));
        ocEval_VarD_PVarL_VarR:
          with POC_Eval_VarD_PVarL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), PFrame(VOffsetL, POffsetL), Frame(VOffsetR), SizeOf(TOC_Eval_VarD_PVarL_VarR));
        ocEval_VarD_PVarL_PVarR:
          with POC_Eval_VarD_PVarL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), Frame(VOffsetD), PFrame(VOffsetL, POffsetL), PFrame(VOffsetR, POffsetR),
              SizeOf(TOC_Eval_VarD_PVarL_PVarR));
        ocEval_PVarD_PtrL_PtrR:
          with POC_Eval_PVarD_PtrL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), PtrName(PtrL), PtrName(PtrR), SizeOf(TOC_Eval_PVarD_PtrL_PtrR));
        ocEval_PVarD_PtrL_VarR:
          with POC_Eval_PVarD_PtrL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), PtrName(PtrL), Frame(VOffsetR), SizeOf(TOC_Eval_PVarD_PtrL_VarR));
        ocEval_PVarD_PtrL_PVarR:
          with POC_Eval_PVarD_PtrL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), PtrName(PtrL), PFrame(VOffsetR, POffsetR),
              SizeOf(TOC_Eval_PVarD_PtrL_PVarR));
        ocEval_PVarD_VarL_PtrR:
          with POC_Eval_PVarD_VarL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), Frame(VOffsetL), PtrName(PtrR), SizeOf(TOC_Eval_PVarD_VarL_PtrR));
        ocEval_PVarD_VarL_VarR:
          with POC_Eval_PVarD_VarL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), Frame(VOffsetL), Frame(VOffsetR), SizeOf(TOC_Eval_PVarD_VarL_VarR));
        ocEval_PVarD_VarL_PVarR:
          with POC_Eval_PVarD_VarL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), Frame(VOffsetL), PFrame(VOffsetR, POffsetR),
              SizeOf(TOC_Eval_PVarD_VarL_PVarR));
        ocEval_PVarD_PVarL_PtrR:
          with POC_Eval_PVarD_PVarL_PtrR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), PFrame(VOffsetL, POffsetL), PtrName(PtrR),
              SizeOf(TOC_Eval_PVarD_PVarL_PtrR));
        ocEval_PVarD_PVarL_VarR:
          with POC_Eval_PVarD_PVarL_VarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), PFrame(VOffsetL, POffsetL), Frame(VOffsetR),
              SizeOf(TOC_Eval_PVarD_PVarL_VarR));
        ocEval_PVarD_PVarL_PVarR:
          with POC_Eval_PVarD_PVarL_PVarR(Code)^ do
            DoEval(Pointer({$IFNDEF FPC}@{$ENDIF}Proc), PFrame(VOffsetD, POffsetD), PFrame(VOffsetL, POffsetL), PFrame(VOffsetR, POffsetR),
              SizeOf(TOC_Eval_PVarD_PVarL_PVarR));

        else
          LapeException(lpeUnknownOC);
      end;

      AddLine(Code - CodeBase);
      Inc(Code, Size);
    end;
    FlushBlock();
  except
    on E: Exception do
      if (Compiler.Emitter.DocPosAt(Code - CodeBase) <> nil) then
        LapeExceptionFmt(lpeRuntime, [E.Message], Compiler.Emitter.DocPosAt(Code - CodeBase)^)
      else
        LapeExceptionFmt(lpeRuntime, [E.Message]);
  end;
end;

end.


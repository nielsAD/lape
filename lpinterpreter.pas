{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  The bytecode interpreter.
}
unit lpinterpreter;

{$I lape.inc}
{$IFNDEF FPC}
  {$UNDEF Lape_Inline}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  lptypes, lpvartypes, lpinterpreter_types, lpinterpreter_handlers;

type
  TCallStack = array of record
    Address: TCodePos;
    CalledFrom: PByte;
    ReturnTo: PByte;
    CallerFrame: PByte;
  end;

  TLapeRaised = class
    Message: lpString;
    Where: TDocPos;
    TracePos: PDocPos;
    Calls: TCallStack;
  end;

  // Whoever holds a TUnwind owns its Raised.
  TUnwind = record
    Raised: TLapeRaised;
    Target: PByte;
  end;

  PTryEntry = ^TTryEntry;
  TTryEntry = record
    // The except part is always before the finally part.
    TryAt, ExceptAt, FinallyAt, EndAt: PByte;
    CallDepth: UInt32;
    Pending: TUnwind;
    Handled: Boolean;
  end;
  TTryStack = array of TTryEntry;

  TLapeCodeRunner = class(TLapeBaseClass)
  protected
    FEmitter: TLapeCodeEmitter;
    FRunning: TInitBool;

    // Frames never move: each is after its caller's in one block, made once.
    FVarStack: TByteArray;
    FFrame: PByte;
    FVarStackTop: PByte;
    FVarStackEnd: PByte;

    FTryStack: TTryStack;
    FTryStackPos: UInt32;

    FCallStack: TCallStack;
    FCallStackPos: UInt32;

    FDefVarStackSize: SizeUInt;
    FDefTryStackSize: SizeUInt;
    FDefCallStackSize: SizeUInt;

    // RunLoop saves its position here as each instruction starts, so an exception can be handled from it.
    FCode: PByte;
    FCodeBase: PByte;

    FUnhandled: TUnwind;

    function ReserveStack(const Size: SizeUInt): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function PopCall: PByte;
    function Unwind(Pending: TUnwind; At: PByte): PByte;
    function UnwindJump(Target: PByte; At: PByte): PByte;
    function NewRaised(E: TObject): TUnwind;
    function HandledException(At: PByte): PTryEntry;
    function DoExceptionMessage(const Code: PByte): PByte;
    function DoExceptionLocation(const Code: PByte): PByte;
    function DoCallerAddress(const Code: PByte): PByte;
    function DoIsScriptMethod(const Code: PByte): PByte;
    function DoScriptMethodName(const Code: PByte): PByte;
    function DoCallStack(const Code: PByte): PByte;
    function DoReRaiseException(const Code: PByte): PByte;
    function DoFrame(const Code: PByte): PByte;
    function DoJmpVar(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoHalt(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoJmpSafeR(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoIncTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoEndTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoIncCall(const Code: PByte; const RecSize: Integer; const Jmp: TCodePos; const ParamSize: TParamSize; const Args: PByte): PByte;
    function DoDecCall_EndTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoIncCall_Var(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoIncCall_PVar(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoIncCall_Ptr(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}

    procedure RunLoop;

    function getRunning: Boolean;
    function getPaused: Boolean;
    function getStopped: Boolean;
  public
    constructor Create(Emitter: TLapeCodeEmitter); reintroduce;

    procedure Run(const InitialJump: TCodePos = 0; const InitialVarStack: TByteArray = nil);

    procedure Resume;
    procedure Pause;
    procedure Stop;

    property isRunning: Boolean read getRunning;
    property isStopped: Boolean read getStopped;
    property isPaused: Boolean read getPaused;

    property DefVarStackSize: SizeUInt read FDefVarStackSize write FDefVarStackSize;
    property DefTryStackSize: SizeUInt read FDefTryStackSize write FDefTryStackSize;
    property DefCallStackSize: SizeUInt read FDefCallStackSize write FDefCallStackSize;
  end;

procedure RunCode(const Emitter: TLapeCodeEmitter; const InitialVarStack: TByteArray = nil; const InitialJump: TCodePos = 0);

implementation

uses
  lpmessages;

{$OverflowChecks Off}
{$CODEALIGN PROC=64, JUMP=32, LOOP=32}

{$i extensions/fastzero.inc}

const
  // Its ocNone leaves the loop. A jump here is Halt.
  opNone: opCode = ocNone;

function GetStackTrace(Emitter: TLapeCodeEmitter; Calls: TCallStack; Pos: PDocPos): lpString;

  function FormatLine(Number: Integer; FuncName: String; Pos: PDocPos): lpString;
  begin
    if (FuncName = 'main') then
      FuncName := '"' + FuncName + '"'
    else
      FuncName := 'function "' + FuncName + '"';

    if (Pos <> nil) and (Pos^.Col <> NullDocPos.Col) and (Pos^.Line <> NullDocPos.Line) then
    begin
      Result := LineEnding + '  ' + IntToStr(Number) + ') Line ' + IntToStr(Pos^.Line) + ' in ' + FuncName;
      if (Pos^.FileName <> '') then
        Result := Result + ' in file "' + Pos^.FileName + '"';
    end else
      Result := LineEnding + '  ' + IntToStr(Number) + ') ' + FuncName;
  end;

var
  i, Number: Integer;
  DocPos: PDocPos;
begin
  Result := 'Stack Trace:';

  if (Length(Calls) = 0) then
    Result := Result + FormatLine(0, 'main', Pos)
  else
  begin
    Result := Result + FormatLine(0, Emitter.CodePointerName[Calls[High(Calls)].Address], Pos);

    Number := 1;
    for i := High(Calls) downto 0 do
    begin
      DocPos := Emitter.DocPosAt(Calls[i].CalledFrom - Emitter.Code);

      if (i > 0) then
        Result := Result + FormatLine(Number, Emitter.CodePointerName[Calls[i - 1].Address], DocPos)
      else
        Result := Result + FormatLine(Number, 'main', DocPos);

      Inc(Number);
    end;
  end;
end;

function IsLapeException(const E: Exception): Boolean;
begin
  Result := (E <> nil) and (E.ClassType = lpException) and (lpException(E).DocPos.Col <> NullDocPos.Col) and (lpException(E).DocPos.Line <> NullDocPos.Line);
end;

// Code Lape generated (helpers, methods added with addGlobalFunc or addDelayedCode) is in a file whose name starts
// with '!'.
function IsInternalDocPos(const DocPos: TDocPos): Boolean;
begin
  Result := (DocPos.FileName <> '') and (DocPos.FileName[1] = '!');
end;

function TLapeCodeRunner.getRunning: Boolean;
begin
  Result := FRunning = bTrue;
end;

function TLapeCodeRunner.getPaused: Boolean;
begin
  Result := FRunning = bUnknown;
end;

function TLapeCodeRunner.getStopped: Boolean;
begin
  Result := FRunning = bFalse;
end;

constructor TLapeCodeRunner.Create(Emitter: TLapeCodeEmitter);
begin
  inherited Create();

  FEmitter := Emitter;

  FDefVarStackSize := 4*1024*1024;
  FDefTryStackSize := 128;
  FDefCallStackSize := 128;
end;

function TLapeCodeRunner.ReserveStack(const Size: SizeUInt): PByte;
begin
  if (Size > PtrUInt(FVarStackEnd - FVarStackTop)) then
    LapeException(lpeOutOfStackRange);
  Result := FVarStackTop;
  Inc(FVarStackTop, Size);
end;

function TLapeCodeRunner.PopCall: PByte;
begin
  FVarStackTop := FFrame;
  Dec(FCallStackPos);
  FFrame := FCallStack[FCallStackPos].CallerFrame;
  Result := FCallStack[FCallStackPos].CalledFrom;
end;

function TLapeCodeRunner.Unwind(Pending: TUnwind; At: PByte): PByte;
var
  Entry: PTryEntry;
  IsJump: Boolean;
begin
  IsJump := (Pending.Raised = nil) and (Pending.Target <> @opNone);

  while True do
  begin
    while (FTryStackPos > 0) and (FTryStack[FTryStackPos - 1].CallDepth = FCallStackPos) do
    begin
      Entry := @FTryStack[FTryStackPos - 1];
      if IsJump and (Pending.Target >= Entry^.TryAt) and (Pending.Target <= Entry^.EndAt) then
        Exit(Pending.Target);

      if (Pending.Raised <> nil) and (Entry^.ExceptAt <> nil) and (At < Entry^.ExceptAt) then
      begin
        Entry^.Pending := Pending;
        Entry^.Handled := True;
        Exit(Entry^.ExceptAt);
      end;

      FreeAndNil(Entry^.Pending.Raised);
      if (Entry^.FinallyAt <> nil) and (At < Entry^.FinallyAt) then
      begin
        Entry^.Pending := Pending;
        Entry^.Handled := False;
        Exit(Entry^.FinallyAt);
      end;

      Dec(FTryStackPos);
    end;

    if IsJump then
      Exit(Pending.Target);
    if (FCallStackPos = 0) then
    begin
      FUnhandled := Pending;
      Exit(@opNone);
    end;
    At := PopCall();
  end;
end;

function TLapeCodeRunner.UnwindJump(Target: PByte; At: PByte): PByte;
var
  Pending: TUnwind;
begin
  Pending.Raised := nil;
  Pending.Target := Target;
  Result := Unwind(Pending, At);
end;

function TLapeCodeRunner.NewRaised(E: TObject): TUnwind;
var
  i: Integer;
  TracePos: PDocPos;
begin
  // Where FCode is in the script. In code Lape generated, that's where the script called into it.
  TracePos := FEmitter.DocPosAt(FCode - FCodeBase);
  i := FCallStackPos;
  while (TracePos <> nil) and IsInternalDocPos(TracePos^) and (i > 0) do
  begin
    Dec(i);
    TracePos := FEmitter.DocPosAt(FCallStack[i].CalledFrom - FCodeBase);
  end;

  Result.Target := nil;
  Result.Raised := TLapeRaised.Create();
  Result.Raised.TracePos := TracePos;
  if (TracePos <> nil) then
    Result.Raised.Where := TracePos^
  else
    Result.Raised.Where := NullDocPos;

  if (E is Exception) and IsLapeException(Exception(E)) then
  begin
    Result.Raised.Message := lpException(E).Error;
    Result.Raised.Where := lpException(E).DocPos;
  end
  else if (E is Exception) then
    Result.Raised.Message := lpString(Exception(E).Message)
  else
    Result.Raised.Message := 'Unknown exception';

  Result.Raised.Calls := Copy(FCallStack, 0, FCallStackPos);
end;

function TLapeCodeRunner.HandledException(At: PByte): PTryEntry;
var
  i: Integer;
begin
  i := Integer(FTryStackPos) - 1;
  while (i >= 0) and (FTryStack[i].CallDepth = FCallStackPos) do
  begin
    with FTryStack[i] do
      if Handled and (Pending.Raised <> nil) and (At >= ExceptAt) and ((FinallyAt = nil) or (At < FinallyAt)) then
        Exit(@FTryStack[i]);
    Dec(i);
  end;
  Result := nil;
end;

function TLapeCodeRunner.DoExceptionMessage(const Code: PByte): PByte;
var
  Handled: PTryEntry;
begin
  Handled := HandledException(Code);
  with POC_InterpreterCall(Code)^ do
    if (Handled <> nil) then
      PlpString(FFrame + VOffsetD)^ := Handled^.Pending.Raised.Message
    else
      PlpString(FFrame + VOffsetD)^ := '';
  Result := Code + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoExceptionLocation(const Code: PByte): PByte;
var
  Handled: PTryEntry;
begin
  Handled := HandledException(Code);
  with POC_InterpreterCall(Code)^ do
    if (Handled <> nil) then
      PPointer(FFrame + VOffsetD)^ := @Handled^.Pending.Raised.Where
    else
      PPointer(FFrame + VOffsetD)^ := nil;
  Result := Code + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoCallerAddress(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(Code)^ do
    if (FCallStackPos < 2) then
      PPointer(FFrame + VOffsetD)^ := nil
    else
      PPointer(FFrame + VOffsetD)^ := Pointer(FCallStack[FCallStackPos - 2].Address);
  Result := Code + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoIsScriptMethod(const Code: PByte): PByte;
var
  Check: PtrUInt;
begin
  with POC_InterpreterCall(Code)^ do
  begin
    Check := PtrUInt(FCodeBase) + PtrUInt(PCodePos(FFrame + VOffsetS)^);
    PBoolean(FFrame + VOffsetD)^ := (Check >= PtrUInt(FCodeBase)) and (Check < PtrUInt(FCodeBase + FEmitter.CodeLen)) and
      (opCodeP(Check)^ = ocFrame);
  end;
  Result := Code + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoScriptMethodName(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(Code)^ do
    {$IFDEF Delphi}
    PShortString(FFrame + VOffsetD)^ := UTF8EncodeToShortString(FEmitter.CodePointerName[PCodePos(FFrame + VOffsetS)^]);
    {$ELSE}
    PShortString(FFrame + VOffsetD)^ := FEmitter.CodePointerName[PCodePos(FFrame + VOffsetS)^];
    {$ENDIF}
  Result := Code + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoCallStack(const Code: PByte): PByte;
var
  SkipCalls: Integer;
  Pos: PDocPos;
begin
  with POC_InterpreterCall(Code)^ do
  begin
    SkipCalls := PInt32(FFrame + VOffsetS)^;
    if (SkipCalls >= 0) and (SkipCalls <= Integer(FCallStackPos)) then
    begin
      if (SkipCalls > 0) then
        Pos := FEmitter.DocPosAt(FCallStack[Integer(FCallStackPos) - SkipCalls].CalledFrom - FCodeBase)
      else
        Pos := FEmitter.DocPosAt(Code - FCodeBase);

      PlpString(FFrame + VOffsetD)^ := GetStackTrace(FEmitter, Copy(FCallStack, 0, Integer(FCallStackPos) - SkipCalls), Pos);
    end;
  end;
  Result := Code + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoReRaiseException(const Code: PByte): PByte;
var
  Handled: PTryEntry;
  Pending: TUnwind;
begin
  Handled := HandledException(Code);
  if (Handled = nil) then
    LapeException(lpeImpossible);

  Pending := Handled^.Pending;
  Handled^.Pending.Raised := nil;
  Handled^.Handled := False;
  Result := Unwind(Pending, Code);
end;

function TLapeCodeRunner.DoFrame(const Code: PByte): PByte;
begin
  with POC_Frame(Code)^ do
    ZeroMem(ReserveStack(Size)^, Size);
  Result := Code + SizeOf(TOC_Frame);
end;

function TLapeCodeRunner.DoJmpVar(const Code: PByte): PByte;
var
  Target: TCodePos;
begin
  Target := PCodePos(FFrame + POC_VarOperand(Code)^.VOffset)^;
  if (Target = 0) then
    LapeException(lpeInvalidJump);

  Result := UnwindJump(PByte(PtrUInt(FCodeBase) + Target), Code);
end;

function TLapeCodeRunner.DoHalt(const Code: PByte): PByte;
begin
  Result := UnwindJump(@opNone, Code);
end;

function TLapeCodeRunner.DoJmpSafeR(const Code: PByte): PByte;
begin
  Result := UnwindJump(PByte(PtrInt(Code) + POC_JmpR(Code)^.Offset), Code);
end;

function TLapeCodeRunner.DoIncTry(const Code: PByte): PByte;
begin
  if (FTryStackPos >= UInt32(Length(FTryStack))) then
    SetLength(FTryStack, FTryStackPos + FDefTryStackSize);

  with POC_IncTry(Code)^, FTryStack[FTryStackPos] do
  begin
    TryAt := Code;
    ExceptAt := nil;
    if (JmpExcept <> 0) then
      ExceptAt := Code + JmpExcept;
    FinallyAt := nil;
    if (JmpFinally <> 0) then
      FinallyAt := Code + JmpFinally;
    EndAt := Code + JmpEnd;
    CallDepth := FCallStackPos;
    Pending.Raised := nil;
    Pending.Target := nil;
    Handled := False;
  end;

  Inc(FTryStackPos);
  Result := Code + SizeOf(TOC_IncTry);
end;

function TLapeCodeRunner.DoEndTry(const Code: PByte): PByte;
var
  Pending: TUnwind;
begin
  Dec(FTryStackPos);
  Pending := FTryStack[FTryStackPos].Pending;
  if FTryStack[FTryStackPos].Handled then
    FreeAndNil(Pending.Raised);

  if (Pending.Raised <> nil) or (Pending.Target <> nil) then
    Result := Unwind(Pending, Code)
  else
    Result := Code + SizeOf(TOC_None);
end;

function TLapeCodeRunner.DoIncCall(const Code: PByte; const RecSize: Integer; const Jmp: TCodePos; const ParamSize: TParamSize; const Args: PByte): PByte;
var
  Target: PByte;
begin
  if (FCallStackPos >= UInt32(Length(FCallStack))) then
    SetLength(FCallStack, FCallStackPos + FDefCallStackSize);

  if (Jmp = 0) then
    LapeException(lpeInvalidJump);
  Target := FCodeBase + Jmp;
  Assert(opCodeP(Target)^ = ocFrame);

  with FCallStack[FCallStackPos] do
  begin
    Address := Jmp;
    CalledFrom := Code;
    ReturnTo := Code + RecSize;
    CallerFrame := FFrame;
  end;

  with POC_Frame(Target)^ do
  begin
    FFrame := ReserveStack(ParamSize + Size);

    // Zeroed, so the next call's values aren't assigned over them.
    if (ParamSize > 0) then
      MoveAndZeroMem(Args^, FFrame^, ParamSize);
    if (Size > 0) then
      ZeroMem(FFrame[ParamSize], Size);
  end;

  Inc(FCallStackPos);
  Result := Target + SizeOf(TOC_Frame);
end;

function TLapeCodeRunner.DoDecCall_EndTry(const Code: PByte): PByte;
var
  Pending: TUnwind;
  At: PByte;
begin
  Dec(FTryStackPos);
  Pending := FTryStack[FTryStackPos].Pending;

  At := Code;
  Result := @opNone;
  if (FCallStackPos > 0) then
  begin
    At := PopCall();
    Result := FCallStack[FCallStackPos].ReturnTo;
  end;
  if (Pending.Raised <> nil) or (Pending.Target <> nil) then
    Result := Unwind(Pending, At);
end;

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

procedure TLapeCodeRunner.RunLoop;
var
  Code: PByte;
begin
  // FRunning is only checked here and after each jump or call.
  if (FRunning <> bTrue) then
    Exit;

  Code := FCode;
  while True do
  begin
    FCode := Code;

    case opCodeP(Code)^ of
      ocNone: Break;
      ocExceptionMessage: Code := DoExceptionMessage(Code);
      ocExceptionLocation: Code := DoExceptionLocation(Code);
      ocCallerAddress: Code := DoCallerAddress(Code);
      ocIsScriptMethod: Code := DoIsScriptMethod(Code);
      ocScriptMethodName: Code := DoScriptMethodName(Code);
      ocCallStack: Code := DoCallStack(Code);
      ocFrame: Code := DoFrame(Code);
      ocJmpVar: begin Code := DoJmpVar(Code); if (FRunning <> bTrue) then Break; end;
      ocHalt: Code := DoHalt(Code);
      ocJmpSafeR: begin Code := DoJmpSafeR(Code); if (FRunning <> bTrue) then Break; end;
      ocIncTry: Code := DoIncTry(Code);
      ocEndTry: Code := DoEndTry(Code);
      ocReRaiseException: Code := DoReRaiseException(Code);
      ocDecCall_EndTry: Code := DoDecCall_EndTry(Code);
      ocIncCall_Var: begin Code := DoIncCall_Var(Code); if (FRunning <> bTrue) then Break; end;
      ocIncCall_PVar: begin Code := DoIncCall_PVar(Code); if (FRunning <> bTrue) then Break; end;
      ocIncCall_Ptr: begin Code := DoIncCall_Ptr(Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Var: begin Code := DoInvokeImported_Var(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_PVar: begin Code := DoInvokeImported_PVar(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Ptr: begin Code := DoInvokeImported_Ptr(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Var_Var: begin Code := DoInvokeImported_Var_Var(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Var_PVar: begin Code := DoInvokeImported_Var_PVar(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Var_Ptr: begin Code := DoInvokeImported_Var_Ptr(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_PVar_Var: begin Code := DoInvokeImported_PVar_Var(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_PVar_PVar: begin Code := DoInvokeImported_PVar_PVar(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_PVar_Ptr: begin Code := DoInvokeImported_PVar_Ptr(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Ptr_Var: begin Code := DoInvokeImported_Ptr_Var(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Ptr_PVar: begin Code := DoInvokeImported_Ptr_PVar(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocInvokeImported_Ptr_Ptr: begin Code := DoInvokeImported_Ptr_Ptr(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocJmpR: begin Code := DoJmpR(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocJmpRIf_Var: begin Code := DoJmpRIf_Var(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocJmpRIf_Ptr: begin Code := DoJmpRIf_Ptr(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocJmpRIf_PVar: begin Code := DoJmpRIf_PVar(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocJmpRIfNot_Var: begin Code := DoJmpRIfNot_Var(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocJmpRIfNot_Ptr: begin Code := DoJmpRIfNot_Ptr(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocJmpRIfNot_PVar: begin Code := DoJmpRIfNot_PVar(FFrame, Code); if (FRunning <> bTrue) then Break; end;
      ocEval_PtrD_PtrL_PtrR: Code := DoEval__PtrD_PtrL_PtrR(FFrame, Code);
      ocEval_PtrD_PtrL_VarR: Code := DoEval__PtrD_PtrL_VarR(FFrame, Code);
      ocEval_PtrD_PtrL_PVarR: Code := DoEval__PtrD_PtrL_PVarR(FFrame, Code);
      ocEval_PtrD_VarL_PtrR: Code := DoEval__PtrD_VarL_PtrR(FFrame, Code);
      ocEval_PtrD_VarL_VarR: Code := DoEval__PtrD_VarL_VarR(FFrame, Code);
      ocEval_PtrD_VarL_PVarR: Code := DoEval__PtrD_VarL_PVarR(FFrame, Code);
      ocEval_PtrD_PVarL_PtrR: Code := DoEval__PtrD_PVarL_PtrR(FFrame, Code);
      ocEval_PtrD_PVarL_VarR: Code := DoEval__PtrD_PVarL_VarR(FFrame, Code);
      ocEval_PtrD_PVarL_PVarR: Code := DoEval__PtrD_PVarL_PVarR(FFrame, Code);
      ocEval_VarD_PtrL_PtrR: Code := DoEval__VarD_PtrL_PtrR(FFrame, Code);
      ocEval_VarD_PtrL_VarR: Code := DoEval__VarD_PtrL_VarR(FFrame, Code);
      ocEval_VarD_PtrL_PVarR: Code := DoEval__VarD_PtrL_PVarR(FFrame, Code);
      ocEval_VarD_VarL_PtrR: Code := DoEval__VarD_VarL_PtrR(FFrame, Code);
      ocEval_VarD_VarL_VarR: Code := DoEval__VarD_VarL_VarR(FFrame, Code);
      ocEval_VarD_VarL_PVarR: Code := DoEval__VarD_VarL_PVarR(FFrame, Code);
      ocEval_VarD_PVarL_PtrR: Code := DoEval__VarD_PVarL_PtrR(FFrame, Code);
      ocEval_VarD_PVarL_VarR: Code := DoEval__VarD_PVarL_VarR(FFrame, Code);
      ocEval_VarD_PVarL_PVarR: Code := DoEval__VarD_PVarL_PVarR(FFrame, Code);
      ocEval_PVarD_PtrL_PtrR: Code := DoEval__PVarD_PtrL_PtrR(FFrame, Code);
      ocEval_PVarD_PtrL_VarR: Code := DoEval__PVarD_PtrL_VarR(FFrame, Code);
      ocEval_PVarD_PtrL_PVarR: Code := DoEval__PVarD_PtrL_PVarR(FFrame, Code);
      ocEval_PVarD_VarL_PtrR: Code := DoEval__PVarD_VarL_PtrR(FFrame, Code);
      ocEval_PVarD_VarL_VarR: Code := DoEval__PVarD_VarL_VarR(FFrame, Code);
      ocEval_PVarD_VarL_PVarR: Code := DoEval__PVarD_VarL_PVarR(FFrame, Code);
      ocEval_PVarD_PVarL_PtrR: Code := DoEval__PVarD_PVarL_PtrR(FFrame, Code);
      ocEval_PVarD_PVarL_VarR: Code := DoEval__PVarD_PVarL_VarR(FFrame, Code);
      ocEval_PVarD_PVarL_PVarR: Code := DoEval__PVarD_PVarL_PVarR(FFrame, Code);

      else
        LapeException(lpeUnknownOC);
    end;
  end;
  FCode := Code;
end;

procedure TLapeCodeRunner.Run(const InitialJump: TCodePos = 0; const InitialVarStack: TByteArray = nil);
var
  i: Integer;
  Error: lpException;
begin
  if (SizeUInt(Length(FVarStack)) <> FDefVarStackSize) then
    SetLength(FVarStack, FDefVarStackSize);
  if (SizeUInt(Length(FTryStack)) < FDefTryStackSize) then
    SetLength(FTryStack, FDefTryStackSize);
  if (SizeUInt(Length(FCallStack)) < FDefCallStackSize) then
    SetLength(FCallStack, FDefCallStackSize);

  if (Length(InitialVarStack) > Length(FVarStack)) then
    LapeException(lpeOutOfStackRange);
  FFrame := PByte(FVarStack);
  FVarStackTop := FFrame + Length(InitialVarStack);
  FVarStackEnd := FFrame + Length(FVarStack);
  if (Length(InitialVarStack) > 0) then
    Move(InitialVarStack[0], FFrame^, Length(InitialVarStack));

  FRunning := bTrue;

  FCodeBase := FEmitter.Code;
  FCode := FCodeBase + InitialJump;

  FTryStackPos := 0;
  FCallStackPos := 0;
  FUnhandled.Raised := nil;
  FUnhandled.Target := nil;

  // The try is here, not in RunLoop, so no instruction pays for it.
  repeat
    try
      RunLoop();
    except
      FCode := Unwind(NewRaised(ExceptObject), FCode);
    end;

    if (FRunning = bUnknown) then
      Sleep(1)
    else if (FRunning = bFalse) then
    begin
      FRunning := bTrue;
      FCode := UnwindJump(@opNone, FCode);
    end;
  until (opCodeP(FCode)^ = ocNone);

  FRunning := bFalse;

  for i := 0 to Integer(FTryStackPos) - 1 do
    FreeAndNil(FTryStack[i].Pending.Raised);
  if (FUnhandled.Raised <> nil) then
  begin
    with FUnhandled.Raised do
      Error := lpException.Create(Format(lpeRuntime, [Message]), Where, GetStackTrace(FEmitter, Calls, TracePos));
    FreeAndNil(FUnhandled.Raised);
    raise Error;
  end;
end;

procedure TLapeCodeRunner.Resume;
begin
  FRunning := bTrue;
end;

procedure TLapeCodeRunner.Pause;
begin
  FRunning := bUnknown;
end;

procedure TLapeCodeRunner.Stop;
begin
  FRunning := bFalse;
end;

procedure RunCode(const Emitter: TLapeCodeEmitter; const InitialVarStack: TByteArray; const InitialJump: TCodePos);
begin
  with TLapeCodeRunner.Create(Emitter) do
  try
    Run(InitialJump, InitialVarStack);
  finally
    Free();
  end;
end;

end.


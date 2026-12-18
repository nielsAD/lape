{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  The bytecode interpreter.
}
unit lpinterpreter;

{$I lape.inc}

interface

uses
  Classes, SysUtils,
  lptypes, lpvartypes, lpinterpreter_types, lpinterpreter_handlers;

const
  EndCode: opCode = ocNone; // Halt

type
  TCallStack = array of record
    Address: TCodePos;
    CalledFrom: PByte;
    ReturnTo: PByte;
    CallerFrame: PByte;
  end;

  TLapeCapturedException = class
    Message: lpString;
    Where: TDocPos;
    TracePos: PDocPos;
    CallStack: TCallStack;
  end;

  PTryEntry = ^TTryEntry;
  TTryEntry = record
    // The except part is always before the finally part.
    TryAt, ExceptAt, FinallyAt, EndAt: PByte;
    CallStackPos: UInt32;
    // What its except or finally part runs for: an exception it owns, or a jump to JumpTo (@EndCode for Halt).
    Raised: TLapeCapturedException;
    JumpTo: PByte;
  end;
  TTryStack = array of TTryEntry;

  ELapeRunnerState = (rsStopped, rsPaused, rsRunning);

  TLapeCodeRunner = class(TLapeBaseClass)
  protected
    FEmitter: TLapeCodeEmitter;
    FState: ELapeRunnerState;

    // Frames never move: each is after its caller's in one block, made once.
    FFrameStack: TByteArray;
    FFrame: PByte;
    FFrameStackTop: PByte;
    FFrameStackEnd: PByte;

    FTryStack: TTryStack;
    FTryStackPos: UInt32;

    FCallStack: TCallStack;
    FCallStackPos: UInt32;

    FDefFrameStackSize: SizeUInt;
    FDefTryStackSize: SizeUInt;
    FDefCallStackSize: SizeUInt;

    // RunLoop saves its position here as each instruction starts, so an exception can be handled from it.
    FCode: PByte;
    FCodeBase: PByte;

    FUnhandled: TLapeCapturedException;

    function ReserveStack(const Size: SizeUInt): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function PopCall: PByte;
    function Unwind(Raised: TLapeCapturedException; JumpTo: PByte; From: PByte): PByte;
    function CaptureException(E: TObject): TLapeCapturedException;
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
    function DoEnterTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoEndExcept(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoEndTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoCallScript(const Code: PByte; const RecSize: Integer; const Jmp: TCodePos; const ParamSize: TParamSize; const Args: PByte): PByte;
    function DoReturn(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoCallScript_Var(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoCallScript_PVar(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoCallScript_Ptr(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}

    procedure RunLoop;

    function getRunning: Boolean;
    function getPaused: Boolean;
    function getStopped: Boolean;
  public
    constructor Create(Emitter: TLapeCodeEmitter); reintroduce;

    procedure Run(const InitialJump: TCodePos = 0; const InitialFrame: TByteArray = nil);

    // To write the initial frame in place: FrameStart gives where it goes, RunFrame runs with it.
    function FrameStart(const FrameSize: SizeUInt): PByte;
    procedure RunFrame(const InitialJump: TCodePos; const FrameSize: SizeUInt);

    procedure Resume;
    procedure Pause;
    procedure Stop;

    property isRunning: Boolean read getRunning;
    property isStopped: Boolean read getStopped;
    property isPaused: Boolean read getPaused;

    property DefFrameStackSize: SizeUInt read FDefFrameStackSize write FDefFrameStackSize;
    property DefTryStackSize: SizeUInt read FDefTryStackSize write FDefTryStackSize;
    property DefCallStackSize: SizeUInt read FDefCallStackSize write FDefCallStackSize;
  end;

procedure RunCode(const Emitter: TLapeCodeEmitter; const InitialFrame: TByteArray = nil; const InitialJump: TCodePos = 0);

implementation

uses
  lpmessages;

{$OverflowChecks Off}
{$IFDEF FPC}
  {$CODEALIGN PROC=64, JUMP=32, LOOP=32}
{$ENDIF}

{$i extensions/fastzero.inc}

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
  Result := FState = rsRunning;
end;

function TLapeCodeRunner.getPaused: Boolean;
begin
  Result := FState = rsPaused;
end;

function TLapeCodeRunner.getStopped: Boolean;
begin
  Result := FState = rsStopped;
end;

constructor TLapeCodeRunner.Create(Emitter: TLapeCodeEmitter);
begin
  inherited Create();

  FEmitter := Emitter;

  FDefFrameStackSize := 4*1024*1024;
  FDefTryStackSize := 128;
  FDefCallStackSize := 128;
end;

function TLapeCodeRunner.ReserveStack(const Size: SizeUInt): PByte;
begin
  if (Size > PtrUInt(FFrameStackEnd - FFrameStackTop)) then
    LapeException(lpeOutOfStackRange);
  Result := FFrameStackTop;
  Inc(FFrameStackTop, Size);
end;

function TLapeCodeRunner.PopCall: PByte;
begin
  FFrameStackTop := FFrame;
  Dec(FCallStackPos);
  FFrame := FCallStack[FCallStackPos].CallerFrame;
  Result := FCallStack[FCallStackPos].CalledFrom;
end;

function TLapeCodeRunner.Unwind(Raised: TLapeCapturedException; JumpTo: PByte; From: PByte): PByte;
var
  Entry: PTryEntry;
  IsJump: Boolean;
begin
  IsJump := (Raised = nil) and (JumpTo <> @EndCode);

  // A method's own try takes anything leaving it, and its Return carries on in the caller.
  while (FTryStackPos > 0) do
  begin
    Entry := @FTryStack[FTryStackPos - 1];
    // Only after leaving a method that was finalizing its locals, whose Return won't run.
    if (FCallStackPos > Entry^.CallStackPos) then
      From := PopCall();

    if IsJump and (JumpTo >= Entry^.TryAt) and (JumpTo <= Entry^.EndAt) then
      Exit(JumpTo);

    if (Raised <> nil) and (Entry^.ExceptAt <> nil) and (From < Entry^.ExceptAt) then
    begin
      Entry^.Raised := Raised;
      Exit(Entry^.ExceptAt);
    end;

    FreeAndNil(Entry^.Raised);
    if (Entry^.FinallyAt <> nil) and (From < Entry^.FinallyAt) then
    begin
      Entry^.Raised := Raised;
      Entry^.JumpTo := JumpTo;
      Exit(Entry^.FinallyAt);
    end;

    Dec(FTryStackPos);
  end;

  // A jump never gets here: its target is in its method's own try. An exception or Halt has left the main block.
  Assert(not IsJump);
  FUnhandled := Raised;
  Result := @EndCode;
end;

function TLapeCodeRunner.CaptureException(E: TObject): TLapeCapturedException;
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

  Result := TLapeCapturedException.Create();
  Result.TracePos := TracePos;
  if (TracePos <> nil) then
    Result.Where := TracePos^
  else
    Result.Where := NullDocPos;

  if (E is Exception) and IsLapeException(Exception(E)) then
  begin
    Result.Message := lpException(E).Error;
    Result.Where := lpException(E).DocPos;
  end
  else if (E is Exception) then
    Result.Message := lpString(Exception(E).Message)
  else
    Result.Message := 'Unknown exception';

  Result.CallStack := Copy(FCallStack, 0, FCallStackPos);
end;

// The compiler only allows GetExceptionMessage, GetExceptionLocation and raise; directly in an except part, so its try
// is the innermost.
function TLapeCodeRunner.DoExceptionMessage(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(Code)^ do
    PlpString(FFrame + VOffsetD)^ := FTryStack[FTryStackPos - 1].Raised.Message;
  Result := Code + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoExceptionLocation(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(Code)^ do
    PPointer(FFrame + VOffsetD)^ := @FTryStack[FTryStackPos - 1].Raised.Where;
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
  Raised: TLapeCapturedException;
begin
  Raised := FTryStack[FTryStackPos - 1].Raised;
  FTryStack[FTryStackPos - 1].Raised := nil;
  Result := Unwind(Raised, nil, Code);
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

  // goto can't be used in a try, so it never leaves one.
  Result := FCodeBase + Target;
end;

function TLapeCodeRunner.DoHalt(const Code: PByte): PByte;
begin
  Result := Unwind(nil, @EndCode, Code);
end;

function TLapeCodeRunner.DoJmpSafeR(const Code: PByte): PByte;
begin
  Result := Unwind(nil, PByte(PtrInt(Code) + POC_JmpR(Code)^.Offset), Code);
end;

function TLapeCodeRunner.DoEnterTry(const Code: PByte): PByte;
begin
  if (FTryStackPos >= UInt32(Length(FTryStack))) then
    SetLength(FTryStack, FTryStackPos + FDefTryStackSize);

  with POC_EnterTry(Code)^, FTryStack[FTryStackPos] do
  begin
    TryAt := Code;
    ExceptAt := nil;
    if (JmpExcept <> 0) then
      ExceptAt := Code + JmpExcept;
    FinallyAt := nil;
    if (JmpFinally <> 0) then
      FinallyAt := Code + JmpFinally;
    EndAt := Code + JmpEnd;
    CallStackPos := FCallStackPos;
    Raised := nil;
    JumpTo := nil;
  end;

  Inc(FTryStackPos);
  Result := Code + SizeOf(TOC_EnterTry);
end;

function TLapeCodeRunner.DoEndExcept(const Code: PByte): PByte;
begin
  FreeAndNil(FTryStack[FTryStackPos - 1].Raised);
  Result := Code + SizeOf(TOC_None);
end;

function TLapeCodeRunner.DoEndTry(const Code: PByte): PByte;
begin
  Dec(FTryStackPos);
  with FTryStack[FTryStackPos] do
    if (Raised <> nil) or (JumpTo <> nil) then
      Result := Unwind(Raised, JumpTo, Code)
    else
      Result := Code + SizeOf(TOC_None);
end;

function TLapeCodeRunner.DoCallScript(const Code: PByte; const RecSize: Integer; const Jmp: TCodePos; const ParamSize: TParamSize; const Args: PByte): PByte;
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

function TLapeCodeRunner.DoReturn(const Code: PByte): PByte;
var
  At: PByte;
begin
  Dec(FTryStackPos);

  At := Code;
  Result := @EndCode;
  if (FCallStackPos > 0) then
  begin
    At := PopCall();
    Result := FCallStack[FCallStackPos].ReturnTo;
  end;
  with FTryStack[FTryStackPos] do
    if (Raised <> nil) or (JumpTo <> nil) then
      Result := Unwind(Raised, JumpTo, At);
end;

function TLapeCodeRunner.DoCallScript_Var(const Code: PByte): PByte;
begin
  with POC_Call_Var(Code)^ do
    Result := DoCallScript(Code, SizeOf(TOC_Call_Var), PCodePos(FFrame + VOffset)^, ParamSize, FFrame + AOffset);
end;

function TLapeCodeRunner.DoCallScript_PVar(const Code: PByte): PByte;
begin
  with POC_Call_PVar(Code)^ do
    Result := DoCallScript(Code, SizeOf(TOC_Call_PVar), PCodePos(PtrInt(PPointer(FFrame + VOffset)^) + POffset)^, ParamSize, FFrame + AOffset);
end;

function TLapeCodeRunner.DoCallScript_Ptr(const Code: PByte): PByte;
begin
  with POC_Call_Ptr(Code)^ do
    Result := DoCallScript(Code, SizeOf(TOC_Call_Ptr), PCodePos(Ptr)^, ParamSize, FFrame + AOffset);
end;

procedure TLapeCodeRunner.RunLoop;
var
  Code: PByte;
begin
  // FState is only checked here and after each jump or call.
  if (FState <> rsRunning) then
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
      ocJmpVar: begin Code := DoJmpVar(Code); if (FState <> rsRunning) then Break; end;
      ocHalt: Code := DoHalt(Code);
      ocJmpSafeR: begin Code := DoJmpSafeR(Code); if (FState <> rsRunning) then Break; end;
      ocEnterTry: Code := DoEnterTry(Code);
      ocEndExcept: Code := DoEndExcept(Code);
      ocEndTry: Code := DoEndTry(Code);
      ocReRaiseException: Code := DoReRaiseException(Code);
      ocReturn: Code := DoReturn(Code);
      ocCallScript_Var: begin Code := DoCallScript_Var(Code); if (FState <> rsRunning) then Break; end;
      ocCallScript_PVar: begin Code := DoCallScript_PVar(Code); if (FState <> rsRunning) then Break; end;
      ocCallScript_Ptr: begin Code := DoCallScript_Ptr(Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Var: begin Code := DoCallImported_Var(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_PVar: begin Code := DoCallImported_PVar(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Ptr: begin Code := DoCallImported_Ptr(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Var_Var: begin Code := DoCallImported_Var_Var(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Var_PVar: begin Code := DoCallImported_Var_PVar(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Var_Ptr: begin Code := DoCallImported_Var_Ptr(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_PVar_Var: begin Code := DoCallImported_PVar_Var(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_PVar_PVar: begin Code := DoCallImported_PVar_PVar(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_PVar_Ptr: begin Code := DoCallImported_PVar_Ptr(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Ptr_Var: begin Code := DoCallImported_Ptr_Var(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Ptr_PVar: begin Code := DoCallImported_Ptr_PVar(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocCallImported_Ptr_Ptr: begin Code := DoCallImported_Ptr_Ptr(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocJmpR: begin Code := DoJmpR(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocJmpRIf_Var: begin Code := DoJmpRIf_Var(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocJmpRIf_Ptr: begin Code := DoJmpRIf_Ptr(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocJmpRIf_PVar: begin Code := DoJmpRIf_PVar(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocJmpRIfNot_Var: begin Code := DoJmpRIfNot_Var(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocJmpRIfNot_Ptr: begin Code := DoJmpRIfNot_Ptr(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocJmpRIfNot_PVar: begin Code := DoJmpRIfNot_PVar(FFrame, Code); if (FState <> rsRunning) then Break; end;
      ocEval_PtrD_PtrL_PtrR: Code := DoEval_PtrD_PtrL_PtrR(FFrame, Code);
      ocEval_PtrD_PtrL_VarR: Code := DoEval_PtrD_PtrL_VarR(FFrame, Code);
      ocEval_PtrD_PtrL_PVarR: Code := DoEval_PtrD_PtrL_PVarR(FFrame, Code);
      ocEval_PtrD_VarL_PtrR: Code := DoEval_PtrD_VarL_PtrR(FFrame, Code);
      ocEval_PtrD_VarL_VarR: Code := DoEval_PtrD_VarL_VarR(FFrame, Code);
      ocEval_PtrD_VarL_PVarR: Code := DoEval_PtrD_VarL_PVarR(FFrame, Code);
      ocEval_PtrD_PVarL_PtrR: Code := DoEval_PtrD_PVarL_PtrR(FFrame, Code);
      ocEval_PtrD_PVarL_VarR: Code := DoEval_PtrD_PVarL_VarR(FFrame, Code);
      ocEval_PtrD_PVarL_PVarR: Code := DoEval_PtrD_PVarL_PVarR(FFrame, Code);
      ocEval_VarD_PtrL_PtrR: Code := DoEval_VarD_PtrL_PtrR(FFrame, Code);
      ocEval_VarD_PtrL_VarR: Code := DoEval_VarD_PtrL_VarR(FFrame, Code);
      ocEval_VarD_PtrL_PVarR: Code := DoEval_VarD_PtrL_PVarR(FFrame, Code);
      ocEval_VarD_VarL_PtrR: Code := DoEval_VarD_VarL_PtrR(FFrame, Code);
      ocEval_VarD_VarL_VarR: Code := DoEval_VarD_VarL_VarR(FFrame, Code);
      ocEval_VarD_VarL_PVarR: Code := DoEval_VarD_VarL_PVarR(FFrame, Code);
      ocEval_VarD_PVarL_PtrR: Code := DoEval_VarD_PVarL_PtrR(FFrame, Code);
      ocEval_VarD_PVarL_VarR: Code := DoEval_VarD_PVarL_VarR(FFrame, Code);
      ocEval_VarD_PVarL_PVarR: Code := DoEval_VarD_PVarL_PVarR(FFrame, Code);
      ocEval_PVarD_PtrL_PtrR: Code := DoEval_PVarD_PtrL_PtrR(FFrame, Code);
      ocEval_PVarD_PtrL_VarR: Code := DoEval_PVarD_PtrL_VarR(FFrame, Code);
      ocEval_PVarD_PtrL_PVarR: Code := DoEval_PVarD_PtrL_PVarR(FFrame, Code);
      ocEval_PVarD_VarL_PtrR: Code := DoEval_PVarD_VarL_PtrR(FFrame, Code);
      ocEval_PVarD_VarL_VarR: Code := DoEval_PVarD_VarL_VarR(FFrame, Code);
      ocEval_PVarD_VarL_PVarR: Code := DoEval_PVarD_VarL_PVarR(FFrame, Code);
      ocEval_PVarD_PVarL_PtrR: Code := DoEval_PVarD_PVarL_PtrR(FFrame, Code);
      ocEval_PVarD_PVarL_VarR: Code := DoEval_PVarD_PVarL_VarR(FFrame, Code);
      ocEval_PVarD_PVarL_PVarR: Code := DoEval_PVarD_PVarL_PVarR(FFrame, Code);

      else
        LapeException(lpeUnknownOC);
    end;
  end;
  FCode := Code;
end;

procedure TLapeCodeRunner.Run(const InitialJump: TCodePos = 0; const InitialFrame: TByteArray = nil);
var
  p: PByte;
begin
  p := FrameStart(Length(InitialFrame));
  if (Length(InitialFrame) > 0) then
    Move(InitialFrame[0], p^, Length(InitialFrame));

  RunFrame(InitialJump, Length(InitialFrame));
end;

function TLapeCodeRunner.FrameStart(const FrameSize: SizeUInt): PByte;
begin
  if (SizeUInt(Length(FFrameStack)) <> FDefFrameStackSize) then
    SetLength(FFrameStack, FDefFrameStackSize);
  if (SizeUInt(Length(FTryStack)) < FDefTryStackSize) then
    SetLength(FTryStack, FDefTryStackSize);
  if (SizeUInt(Length(FCallStack)) < FDefCallStackSize) then
    SetLength(FCallStack, FDefCallStackSize);

  if (FrameSize > SizeUInt(Length(FFrameStack))) then
    LapeException(lpeOutOfStackRange);
  Result := PByte(FFrameStack);
end;

procedure TLapeCodeRunner.RunFrame(const InitialJump: TCodePos; const FrameSize: SizeUInt);
var
  i: Integer;
  Error: lpException;
begin
  Assert(FrameSize <= SizeUInt(Length(FFrameStack)));

  FFrame := PByte(FFrameStack);
  FFrameStackTop := FFrame + FrameSize;
  FFrameStackEnd := FFrame + Length(FFrameStack);

  FState := rsRunning;

  FCodeBase := FEmitter.Code;
  FCode := FCodeBase + InitialJump;

  FTryStackPos := 0;
  FCallStackPos := 0;
  FUnhandled := nil;

  // The try is here, not in RunLoop, so no instruction pays for it.
  repeat
    try
      RunLoop();
    except
      FCode := Unwind(CaptureException(ExceptObject), nil, FCode);
    end;

    if (FState = rsPaused) then
      Sleep(1)
    else if (FState = rsStopped) then
    begin
      FState := rsRunning;
      FCode := Unwind(nil, @EndCode, FCode);
    end;
  until (opCodeP(FCode)^ = ocNone);

  FState := rsStopped;

  for i := 0 to Integer(FTryStackPos) - 1 do
    FreeAndNil(FTryStack[i].Raised);
  if (FUnhandled <> nil) then
  begin
    with FUnhandled do
      Error := lpException.CreateRuntime(Message, Where, GetStackTrace(FEmitter, CallStack, TracePos));
    FreeAndNil(FUnhandled);
    raise Error;
  end;
end;

procedure TLapeCodeRunner.Resume;
begin
  FState := rsRunning;
end;

procedure TLapeCodeRunner.Pause;
begin
  FState := rsPaused;
end;

procedure TLapeCodeRunner.Stop;
begin
  FState := rsStopped;
end;

procedure RunCode(const Emitter: TLapeCodeEmitter; const InitialFrame: TByteArray; const InitialJump: TCodePos);
begin
  with TLapeCodeRunner.Create(Emitter) do
  try
    Run(InitialJump, InitialFrame);
  finally
    Free();
  end;
end;

end.


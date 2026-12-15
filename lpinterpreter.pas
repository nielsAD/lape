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
  lptypes, lpvartypes, lpinterpreter_types;

type
  TStackTraceInfo = array of record
    Address: TCodePos;
    CalledFrom: PByte;
  end;

  TJumpException = class
    Obj: Exception;
    Pos: PDocPos;
    StackTraceInfo: TStackTraceInfo;
  end;

  TTryStack = array of record
    Jmp: PByte;
    JmpFinally: PByte;
  end;

  TInJump = record
    JumpException: TJumpException;
    JumpSafe: PByte;
  end;

  TCallStack = array of record
    Address: TCodePos;
    CalledFrom: PByte;
    JumpBack: PByte;
    CallerFrame: PByte;
    Jump: TInJump;
  end;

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
    FInJump: TInJump;

    FCallStack: TCallStack;
    FCallStackPos: UInt32;

    FDefVarStackSize: SizeUInt;
    FDefTryStackSize: SizeUInt;
    FDefCallStackSize: SizeUInt;

    // RunLoop saves its position here as each instruction starts, so an exception can be handled from it.
    FCode: PByte;
    FCodeBase: PByte;

    FPreviousException: record
      Exists: Boolean;
      Msg: lpString;
      Loc: TDocPos;
    end;

    function ReserveStack(const Size: SizeUInt): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function ScriptDocPos(At: PByte): PDocPos;
    function HandleException: PByte;
    function HandleSafeJump(const Code: PByte): PByte;
    function DoExceptionMessage(const Code: PByte): PByte;
    function DoExceptionLocation(const Code: PByte): PByte;
    function DoCallerAddress(const Code: PByte): PByte;
    function DoIsScriptMethod(const Code: PByte): PByte;
    function DoScriptMethodName(const Code: PByte): PByte;
    function DoCallStack(const Code: PByte): PByte;
    function DoReRaiseException(const Code: PByte): PByte;
    function DoFrame(const Code: PByte): PByte;
    function DoJmpVar(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoJmpSafe(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoJmpSafeR(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoIncTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoDecTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoEndTry(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
    function DoCatchException(const Code: PByte): PByte;
    function DoIncCall(const Code: PByte; const RecSize: Integer; const Jmp: TCodePos; const ParamSize: TParamSize; const Args: PByte): PByte;
    function DoDecCall(const Code: PByte): PByte; {$IFDEF Lape_Inline}inline;{$ENDIF}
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
  // Its ocNone leaves the loop.
  opNone: opCode = ocNone;
  InEmptyJump: TInJump = (JumpException: nil; JumpSafe: nil);

function GetStackTrace(Emitter: TLapeCodeEmitter; StackTraceInfo: TStackTraceInfo; Pos: PDocPos): lpString;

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

  if (Length(StackTraceInfo) = 0) then
    Result := Result + FormatLine(0, 'main', Pos)
  else
  begin
    Result := Result + FormatLine(0, Emitter.CodePointerName[StackTraceInfo[High(StackTraceInfo)].Address], Pos);

    Number := 1;
    for i := High(StackTraceInfo) downto 0 do
    begin
      DocPos := Emitter.DocPosAt(StackTraceInfo[i].CalledFrom - Emitter.Code);

      if (i > 0) then
        Result := Result + FormatLine(Number, Emitter.CodePointerName[StackTraceInfo[i - 1].Address], DocPos)
      else
        Result := Result + FormatLine(Number, 'main', DocPos);

      Inc(Number);
    end;
  end;
end;

procedure MergeJumps(var AJump: TInJump; const Merge: TInJump); {$IFDEF Lape_Inline}inline;{$ENDIF}
begin
  if (Merge.JumpException <> nil) then
  begin
    if (AJump.JumpException <> nil) and (AJump.JumpException <> Merge.JumpException) then
      Merge.JumpException.Free()
    else
      AJump.JumpException := Merge.JumpException;
  end;

  if (Merge.JumpSafe > AJump.JumpSafe) then
    AJump.JumpSafe := Merge.JumpSafe;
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

// Where the instruction at At is in the script. In code Lape generated, that's where the script called into it.
function TLapeCodeRunner.ScriptDocPos(At: PByte): PDocPos;
var
  i: Integer;
begin
  Result := FEmitter.DocPosAt(At - FCodeBase);
  i := FCallStackPos;
  while (Result <> nil) and IsInternalDocPos(Result^) and (i > 0) do
  begin
    Dec(i);
    Result := FEmitter.DocPosAt(FCallStack[i].CalledFrom - FCodeBase);
  end;
end;

function TLapeCodeRunner.HandleException: PByte;
begin
  if (FTryStackPos > 0) then
  begin
    Dec(FTryStackPos);
    Result := FTryStack[FTryStackPos].Jmp;
  end else
    raise FInJump.JumpException.Obj;
end;

function TLapeCodeRunner.HandleSafeJump(const Code: PByte): PByte;
var
  IsEndJump: Boolean;
begin
  IsEndJump := (FCodeBase = PByte(PtrUInt(FInJump.JumpSafe) - EndJump));

  while (FTryStackPos > 0) and (IsEndJump or (FTryStack[FTryStackPos - 1].Jmp < FInJump.JumpSafe)) and (FTryStack[FTryStackPos - 1].JmpFinally = nil) do
    Dec(FTryStackPos);

  if (FTryStackPos > 0) and (IsEndJump or (FTryStack[FTryStackPos - 1].Jmp < FInJump.JumpSafe)) and  (FTryStack[FTryStackPos - 1].JmpFinally <> nil) then
  begin
    Assert(IsEndJump or (FTryStack[FTryStackPos - 1].JmpFinally >= Code));
    Dec(FTryStackPos);
    Result := FTryStack[FTryStackPos].JmpFinally;
  end
  else if IsEndJump then
    Result := @opNone
  else
  begin
    Result := FInJump.JumpSafe;
    FInJump.JumpSafe := nil;
  end;
end;

function TLapeCodeRunner.DoExceptionMessage(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(PtrUInt(Code) + ocSize)^ do
    if FPreviousException.Exists then
      PlpString(FFrame + VOffsetD)^ := FPreviousException.Msg
    else
      PlpString(FFrame + VOffsetD)^ := '';
  Result := Code + ocSize + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoExceptionLocation(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(PtrUInt(Code) + ocSize)^ do
    if FPreviousException.Exists then
      PPointer(FFrame + VOffsetD)^ := @FPreviousException.Loc
    else
      PPointer(FFrame + VOffsetD)^ := nil;
  Result := Code + ocSize + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoCallerAddress(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(PtrUInt(Code) + ocSize)^ do
    if (FCallStackPos < 2) then
      PPointer(FFrame + VOffsetD)^ := nil
    else
      PPointer(FFrame + VOffsetD)^ := Pointer(FCallStack[FCallStackPos - 2].Address);
  Result := Code + ocSize + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoIsScriptMethod(const Code: PByte): PByte;
var
  Check: PtrUInt;
begin
  with POC_InterpreterCall(PtrUInt(Code) + ocSize)^ do
  begin
    Check := PtrUInt(FCodeBase) + PtrUInt(PCodePos(FFrame + VOffsetS)^);
    PBoolean(FFrame + VOffsetD)^ := (Check >= PtrUInt(FCodeBase)) and (Check < PtrUInt(FCodeBase + FEmitter.CodeLen)) and
      (opCodeP(Check)^ = ocFrame);
  end;
  Result := Code + ocSize + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoScriptMethodName(const Code: PByte): PByte;
begin
  with POC_InterpreterCall(PtrUInt(Code) + ocSize)^ do
    {$IFDEF Delphi}
    PShortString(FFrame + VOffsetD)^ := UTF8EncodeToShortString(FEmitter.CodePointerName[PCodePos(FFrame + VOffsetS)^]);
    {$ELSE}
    PShortString(FFrame + VOffsetD)^ := FEmitter.CodePointerName[PCodePos(FFrame + VOffsetS)^];
    {$ENDIF}
  Result := Code + ocSize + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoCallStack(const Code: PByte): PByte;
var
  StackTraceInfo: TStackTraceInfo;
  SkipCalls, i: Integer;
  Pos: PDocPos;
begin
  with POC_InterpreterCall(PtrUInt(Code) + ocSize)^ do
  begin
    SkipCalls := PInt32(FFrame + VOffsetS)^;
    if (SkipCalls >= 0) and (SkipCalls <= Integer(FCallStackPos)) then
    begin
      SetLength(StackTraceInfo, Integer(FCallStackPos) - SkipCalls);
      for i := 0 to High(StackTraceInfo) do
      begin
        StackTraceInfo[i].Address := FCallStack[i].Address;
        StackTraceInfo[i].CalledFrom := FCallStack[i].CalledFrom;
      end;

      if (SkipCalls > 0) then
        Pos := FEmitter.DocPosAt(FCallStack[Integer(FCallStackPos) - SkipCalls].CalledFrom - FCodeBase)
      else
        Pos := FEmitter.DocPosAt(Code - FCodeBase);

      PlpString(FFrame + VOffsetD)^ := GetStackTrace(FEmitter, StackTraceInfo, Pos);
    end;
  end;
  Result := Code + ocSize + SizeOf(TOC_InterpreterCall);
end;

function TLapeCodeRunner.DoReRaiseException(const Code: PByte): PByte;
begin
  if (not FPreviousException.Exists) then
    LapeException(lpeImpossible);

  LapeException(FPreviousException.Msg, FPreviousException.Loc);
  Result := Code + ocSize;
end;

function TLapeCodeRunner.DoFrame(const Code: PByte): PByte;
begin
  with POC_Frame(PtrUInt(Code) + ocSize)^ do
    ZeroMem(ReserveStack(Size)^, Size);
  Result := Code + SizeOf(TOC_Frame) + ocSize;
end;

function TLapeCodeRunner.DoJmpVar(const Code: PByte): PByte;
var
  Target: TCodePos;
begin
  Target := PCodePos(FFrame + POC_VarOperand(PtrUInt(Code) + ocSize)^.VOffset)^;
  if (Target = 0) then
    LapeException(lpeInvalidJump);

  FInJump.JumpSafe := FCodeBase + Target;
  Result := HandleSafeJump(Code);
end;

function TLapeCodeRunner.DoJmpSafe(const Code: PByte): PByte;
begin
  FInJump.JumpSafe := FCodeBase + PCodePos(PtrUInt(Code) + ocSize)^;
  Result := HandleSafeJump(Code);
end;

function TLapeCodeRunner.DoJmpSafeR(const Code: PByte): PByte;
begin
  FInJump.JumpSafe := Code + PCodeOffset(PtrUInt(Code) + ocSize)^;
  Result := HandleSafeJump(Code);
end;

function TLapeCodeRunner.DoIncTry(const Code: PByte): PByte;
begin
  if (FTryStackPos >= UInt32(Length(FTryStack))) then
    SetLength(FTryStack, FTryStackPos + FDefTryStackSize);

  with POC_IncTry(PtrUInt(Code) + ocSize)^ do
  begin
    FTryStack[FTryStackPos].Jmp := Code + Jmp;
    if (JmpFinally = Try_NoFinally) then
      FTryStack[FTryStackPos].JmpFinally := nil
    else if (JmpFinally = Try_NoExcept) then
      FTryStack[FTryStackPos].JmpFinally := FTryStack[FTryStackPos].Jmp
    else
      FTryStack[FTryStackPos].JmpFinally := Code + Int32(JmpFinally) + Jmp;
  end;

  Inc(FTryStackPos);
  Result := Code + ocSize + SizeOf(TOC_IncTry);
end;

function TLapeCodeRunner.DoDecTry(const Code: PByte): PByte;
begin
  Dec(FTryStackPos);
  Result := Code + ocSize;
end;

function TLapeCodeRunner.DoEndTry(const Code: PByte): PByte;
begin
  if (FInJump.JumpException <> nil) then
    Result := HandleException()
  else if (FInJump.JumpSafe <> nil) then
    Result := HandleSafeJump(Code)
  else
    Result := Code + ocSize;

  FPreviousException.Exists := False;
end;

function TLapeCodeRunner.DoCatchException(const Code: PByte): PByte;
begin
  if (FInJump.JumpException <> nil) then
  begin
    FPreviousException.Exists := True;

    if IsLapeException(FInJump.JumpException.Obj) then
    begin
      FPreviousException.Msg := lpException(FInJump.JumpException.Obj).Error;
      FPreviousException.Loc := lpException(FInJump.JumpException.Obj).DocPos;
    end else
    begin
      FPreviousException.Msg := FInJump.JumpException.Obj.Message;
      if (FInJump.JumpException.Pos <> nil) then
        FPreviousException.Loc := FInJump.JumpException.Pos^;
    end;

    FInJump.JumpException.Obj.Free();

    FreeAndNil(FInJump.JumpException);
  end;

  Result := Code + ocSize;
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
    JumpBack := Code + ocSize + RecSize;
    CallerFrame := FFrame;
  end;

  with POC_Frame(Target + ocSize)^ do
  begin
    FFrame := ReserveStack(ParamSize + Size);

    // Zeroed, so the next call's values aren't assigned over them.
    if (ParamSize > 0) then
      MoveAndZeroMem(Args^, FFrame^, ParamSize);
    if (Size > 0) then
      ZeroMem(FFrame[ParamSize], Size);
  end;

  FCallStack[FCallStackPos].Jump := FInJump;
  FInJump := InEmptyJump;
  Inc(FCallStackPos);
  Result := Target + ocSize + SizeOf(TOC_Frame);
end;

function TLapeCodeRunner.DoDecCall(const Code: PByte): PByte;
begin
  if (FCallStackPos <= 0) then
    Result := @opNone
  else
  begin
    FVarStackTop := FFrame;
    Dec(FCallStackPos);
    with FCallStack[FCallStackPos] do
    begin
      Result := JumpBack;
      FFrame := CallerFrame;
      MergeJumps(FInJump, Jump);
    end;
  end;
end;

function TLapeCodeRunner.DoDecCall_EndTry(const Code: PByte): PByte;
var
  tmp: TInJump;
begin
  tmp := FInJump;
  Result := DoDecCall(Code);
  if (tmp.JumpException = FInJump.JumpException) and (FInJump.JumpException <> nil) then
    Result := HandleException()
  else if (tmp.JumpSafe = FInJump.JumpSafe) and (FInJump.JumpSafe <> nil) then
    Result := HandleSafeJump(Result);
end;

{$I lpinterpreter_doinvoke.inc}
{$I lpinterpreter_dojump.inc}
{$I lpinterpreter_doeval.inc}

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
      ocJmpSafe: Code := DoJmpSafe(Code);
      ocJmpSafeR: begin Code := DoJmpSafeR(Code); if (FRunning <> bTrue) then Break; end;
      ocIncTry: Code := DoIncTry(Code);
      ocDecTry: Code := DoDecTry(Code);
      ocEndTry: Code := DoEndTry(Code);
      ocCatchException: Code := DoCatchException(Code);
      ocReRaiseException: Code := DoReRaiseException(Code);
      ocDecCall: Code := DoDecCall(Code);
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
  StackTrace: lpString;
  i: Integer;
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

  FPreviousException.Exists := False;
  FPreviousException.Msg := '';
  FPreviousException.Loc := NullDocPos;

  FTryStackPos := 0;
  FCallStackPos := 0;
  FInJump := InEmptyJump;

  try
    // The try is here, not in RunLoop, so no instruction pays for it.
    repeat
      try
        RunLoop();
      except
        if (FInJump.JumpException = nil) or (ExceptObject <> FInJump.JumpException.Obj) then
        begin
          if (FInJump.JumpException = nil) then
            FInJump.JumpException := TJumpException.Create();

          SetLength(FInJump.JumpException.StackTraceInfo, FCallStackPos);
          for i := 0 to FCallStackPos - 1 do
          begin
            FInJump.JumpException.StackTraceInfo[i].Address    := FCallStack[i].Address;
            FInJump.JumpException.StackTraceInfo[i].CalledFrom := FCallStack[i].CalledFrom;
          end;

          FInJump.JumpException.Pos := ScriptDocPos(FCode);
        end;
        FInJump.JumpException.Obj := Exception(AcquireExceptionObject());

        FCode := HandleException();
      end;

      if (FRunning = bUnknown) then
        Sleep(1)
      else if (FRunning = bFalse) then
      begin
        FRunning := bTrue;
        FInJump.JumpSafe := FCodeBase + EndJump;
        FCode := HandleSafeJump(FCode);
      end;
    until (opCodeP(FCode)^ = ocNone);
  except
    on E: Exception do
    begin
      FRunning := bFalse;

      StackTrace := GetStackTrace(FEmitter, FInJump.JumpException.StackTraceInfo, FInJump.JumpException.Pos);
      if IsLapeException(E) then
        LapeExceptionRuntime(E as lpException, StackTrace)
      else
      if (FInJump.JumpException <> nil) and (E = FInJump.JumpException.Obj) and (FInJump.JumpException.Pos <> nil) then
        LapeExceptionRuntime(E, StackTrace, FInJump.JumpException.Pos^)
      else
        LapeExceptionRuntime(E, StackTrace, NullDocPos);
    end;
  end;

  FRunning := bFalse;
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
  FRunning := bFalse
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


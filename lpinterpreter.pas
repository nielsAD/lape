{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

  Opcodes and bytecode interpreter.
}
unit lpinterpreter;

{$I lape.inc}
{$IFNDEF FPC}
  {$UNDEF Lape_Inline}
{$ENDIF}

interface

uses
  Classes, SysUtils,
  lptypes, lpvartypes, lpinterpreter_types, lpinterpreter_debugevals;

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

  TVarStackStack = array of record
    Stack: TByteArray;
    Pos: UInt32;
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
    VarStackP: UInt32;
    Jump: TInJump;
  end;

  TLapeCodeRunner = class(TLapeBaseClass)
  protected
    FEmitter: TLapeCodeEmitter;
    FRunning: TInitBool;

    FVarStack: TByteArray;
    FVarStackIndex, FVarStackPos, FVarStackLen: UInt32;
    FVarStackStack: TVarStackStack;

    FTryStack: TTryStack;
    FTryStackPos: UInt32;
    FInJump: TInJump;

    FCallStack: TCallStack;
    FCallStackPos: UInt32;

    FDefVarStackSize: SizeUInt;
    FDefVarStackStackSize: SizeUInt;
    FDefTryStackSize: SizeUInt;
    FDefCallStackSize: SizeUInt;

    FStacksAllocated: Boolean;

    {$IFDEF Lape_InterpreterDebug_EvalUsage}
    FDebugEvals: TLapeDebugEvals;
    {$ENDIF}

    function getRunning: Boolean;
    function getPaused: Boolean;
    function getStopped: Boolean;
  public
    constructor Create(Emitter: TLapeCodeEmitter); reintroduce;
    destructor Destroy; override;

    procedure Run(const InitialJump: TCodePos = 0; const InitialVarStack: TByteArray = nil);

    procedure Resume;
    procedure Pause;
    procedure Stop;

    property isRunning: Boolean read getRunning;
    property isStopped: Boolean read getStopped;
    property isPaused: Boolean read getPaused;

    property DefVarStackSize: SizeUInt read FDefVarStackSize write FDefVarStackSize;
    property DefVarStackStackSize: SizeUInt read FDefVarStackStackSize write FDefVarStackStackSize;
    property DefTryStackSize: SizeUInt read FDefTryStackSize write FDefTryStackSize;
    property DefCallStackSize: SizeUInt read FDefCallStackSize write FDefCallStackSize;
  end;

procedure RunCode(const Emitter: TLapeCodeEmitter; const InitialVarStack: TByteArray = nil; const InitialJump: TCodePos = 0);

implementation

uses
  lpmessages;

{$IFDEF Lape_InterpreterDebug_ScriptMethodInvokes} {$DEFINE DEBUG_INVOKE}      {$ENDIF}
{$IFDEF Lape_InterpreterDebug_StackResize}         {$DEFINE DEBUG_STACKRESIZE} {$ENDIF}
{$IFDEF Lape_InterpreterDebug_StackUsage}          {$DEFINE DEBUG_STACKUSAGE}  {$ENDIF}
{$IFDEF Lape_InterpreterDebug_EvalUsage}           {$DEFINE DEBUG_EVALUSAGE}   {$ENDIF}

{$OverflowChecks Off}

{$IFDEF FPC}
  {$IFDEF Lape_UseFPCTrunk_FillChar}
    {$i extensions/fpctrunkfillchar.inc}
  {$ENDIF}
{$ENDIF}

const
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
  Result := (E <> nil) and (E.ClassType = lpException) and (lpException(e).DocPos.Col <> NullDocPos.Col) and (lpException(e).DocPos.Line <> NullDocPos.Line);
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

  FDefVarStackSize      := 1024*16;
  FDefVarStackStackSize := 64;
  FDefTryStackSize      := 128;
  FDefCallStackSize     := 128;

  {$IFDEF DEBUG_EVALUSAGE}
  FDebugEvals := TLapeDebugEvals.Create();
  {$ENDIF}
end;

destructor TLapeCodeRunner.Destroy;
{$IFDEF DEBUG_STACKUSAGE}
var I: Integer;
{$ENDIF}
begin
  inherited Destroy();

  {$IFDEF DEBUG_STACKUSAGE}
  for I := 0 to High(FCallStack) do
    if FCallStack[I].Address = 0 then
    begin
      WriteLn('FCallStack MaxDepth=', I);
      Break;
    end;
  for I := 0 to High(FTryStack) do
    if FTryStack[I].Jmp = nil then
    begin
      WriteLn('FTryStack MaxDepth=', I);
      Break;
    end;

  for I := 0 to High(FVarStackStack) do
    if (Length(FVarStackStack[I].FStack) > 0) then
      WriteLn('FVarStackStack[',I,'] Length=', Length(FVarStackStack[I].FStack));
  {$ENDIF}

  {$IFDEF DEBUG_EVALUSAGE}
  FDebugEvals.Free();
  {$ENDIF}
end;

procedure TLapeCodeRunner.Run(const InitialJump: TCodePos = 0; const InitialVarStack: TByteArray = nil);
const
  opNone: opCode = ocNone;
var
  Code: PByte;
  CodeBase: PByte;
  CodeUpper: PByte;

  PreviousException: record
    Exists: Boolean;
    Msg: lpString;
    Loc: TDocPos;
  end;

  function NeedMoreVarStack(const Size: UInt32): Boolean; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    Result := FVarStackLen + Size > Length(FVarStack);
    if not Result then
    begin
      FVarStackPos := FVarStackLen;
      FVarStackLen := FVarStackLen + Size;
    end;
  end;

  function NeedMoreGrowVarStack(const Size: UInt32): Boolean; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    Result := FVarStackLen + Size > Length(FVarStack);
    if not Result then
      FVarStackLen := FVarStackLen + Size;
  end;

  procedure ExpandVarStack(const Size: UInt32);
  begin
    Assert(FVarStackLen + Size > Length(FVarStack));
    FVarStackStack[FVarStackIndex].Pos := FVarStackLen;

    Inc(FVarStackIndex);
    if (FVarStackIndex >= UInt32(Length(FVarStackStack))) then
      SetLength(FVarStackStack, FVarStackIndex + FDefVarStackStackSize);

    FVarStackPos := 0;
    FVarStackLen := Size;
    FVarStack := FVarStackStack[FVarStackIndex].Stack;

    {$IFDEF DEBUG_STACKRESIZE}
    if (Size > Length(FVarStack)) then
      WriteLn('[Resize]: ExpandVarStack Index=', FVarStackIndex, ' Need=', Size, ' Current=', Length(FVarStack));
    {$ENDIF}

    if (Size > Length(FVarStack)) then
      if (Size > FDefVarStackSize) then
        SetLength(FVarStack, Size)
      else
      if (FVarStack = nil) then
        SetLength(FVarStack, FDefVarStackSize);

    FVarStackStack[FVarStackIndex].Stack := FVarStack;
  end;

  procedure GrowVarStack(const Size: UInt32);
  var
    OldLen: UInt32;
  begin
    Assert(FVarStackLen + Size > Length(FVarStack));

    if (FVarStackPos = 0) then
    begin
      Inc(FVarStackLen, Size);
      SetLength(FVarStack, FVarStackLen);
      FVarStackStack[FVarStackIndex].Stack := FVarStack;
    end
    else
    if (FVarStackLen = FVarStackPos) then
      ExpandVarStack(Size)
    else
    begin
      OldLen := FVarStackLen - FVarStackPos;
      ExpandVarStack(Size + OldLen);
      with FVarStackStack[FVarStackIndex - 1] do
      begin
        Dec(Pos, OldLen);
        Move(Stack[Pos], FVarStack[0], OldLen);
      end;
    end;
  end;

  procedure JumpTo(const Target: TCodePos); {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    if (Target = 0) then
      LapeException(lpeInvalidJump);
    Code := PByte(PtrUInt(CodeBase) + Target);
  end;

  procedure JumpToRelative(const Offset: TCodeOffset); {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    Inc(Code, Offset);
  end;

  procedure HandleException;
  begin
    if (FTryStackPos > 0) then
    begin
      Dec(FTryStackPos);
      Code := FTryStack[FTryStackPos].Jmp;
    end else
      raise FInJump.JumpException.Obj;
  end;

  procedure HandleSafeJump; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    IsEndJump: Boolean;
  begin
    IsEndJump := (CodeBase = PByte(PtrUInt(FInJump.JumpSafe) - EndJump));

    while (FTryStackPos > 0) and (IsEndJump or (FTryStack[FTryStackPos - 1].Jmp < FInJump.JumpSafe)) and (FTryStack[FTryStackPos - 1].JmpFinally = nil) do
      Dec(FTryStackPos);

    if (FTryStackPos > 0) and (IsEndJump or (FTryStack[FTryStackPos - 1].Jmp < FInJump.JumpSafe)) and  (FTryStack[FTryStackPos - 1].JmpFinally <> nil) then
    begin
      Assert(IsEndJump or (FTryStack[FTryStackPos - 1].JmpFinally >= Code));
      Dec(FTryStackPos);
      Code := FTryStack[FTryStackPos].JmpFinally;
    end
    else if (CodeBase = PByte(PtrUInt(FInJump.JumpSafe) - EndJump)) then
      Code := @opNone
    else
    begin
      Code := FInJump.JumpSafe;
      FInJump.JumpSafe := nil;
    end;
  end;

  procedure PushToVar(const Size: TStackOffset; const Args: PByte); {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    // force inlining of:
    // if NeedMoreVarStack(Size) then
    //   ExpandVarStack(Size);
    if FVarStackLen + Size <= Length(FVarStack) then
    begin
      FVarStackPos := FVarStackLen;
      FVarStackLen := FVarStackLen + Size;
    end else
      ExpandVarStack(Size);

    // Args is in the caller's frame, which stays where it is: a new frame that doesn't fit goes in a new block.
    // The values in Args now belong to the new frame. Zeroed, so the next call's values aren't assigned over them.
    if (Size > 0) then
    begin
      Move(Args^, FVarStack[FVarStackPos], Size);
      FillChar(Args^, Size, 0);
    end;
  end;

  // GetExceptionMessage, GetCallerAddress, DumpCallStack, ...: writes the state of the interpreter Kind names to the
  // result variable.
  // Where the instruction at At is in the script. In code Lape generated, that's where the script called into it.
  function ScriptDocPos(At: PByte): PDocPos;
  var
    i: Integer;
  begin
    Result := FEmitter.DocPosAt(At - CodeBase);
    i := FCallStackPos;
    while (Result <> nil) and IsInternalDocPos(Result^) and (i > 0) do
    begin
      Dec(i);
      Result := FEmitter.DocPosAt(FCallStack[i].CalledFrom - CodeBase);
    end;
  end;

  procedure DoGetInterpreterInfo;
  var
    Dest, Param: Pointer;
    Check: PtrUInt;
    StackTraceInfo: TStackTraceInfo;
    SkipCalls, i: Integer;
    Pos: PDocPos;
  begin
    with POC_InterpreterInfo(PtrUInt(Code) + ocSize)^ do
    begin
      Dest := @FVarStack[FVarStackPos + VOffsetD];
      Param := @FVarStack[FVarStackPos + VOffsetS];

      case Kind of
        iiExceptionMessage:
          if PreviousException.Exists then
            PlpString(Dest)^ := PreviousException.Msg
          else
            PlpString(Dest)^ := '';

        iiExceptionLocation:
          if PreviousException.Exists then
            PPointer(Dest)^ := @PreviousException.Loc
          else
            PPointer(Dest)^ := nil;

        iiExceptionLocationStr:
          if PreviousException.Exists then
            with PreviousException.Loc do
            begin
              PlpString(Dest)^ := '';
              if (Line > 0) and (Col > 0) then
                PlpString(Dest)^ := 'Line ' + IntToStr(Line) + ', Column ' + IntToStr(Col);
              if (FileName <> '') then
                PlpString(Dest)^ := PlpString(Dest)^ + ' in file "' + FileName + '"';
            end
          else
            PlpString(Dest)^ := 'Unknown';

        iiCallerAddress:
          if (FCallStackPos < 2) then
            PPointer(Dest)^ := nil
          else
            PPointer(Dest)^ := Pointer(FCallStack[FCallStackPos - 2].Address);

        iiIsScriptMethod:
          begin
            Check := PtrUInt(CodeBase) + PtrUInt(PCodePos(Param)^);
            PEvalBool(Dest)^ := (Check >= PtrUInt(CodeBase)) and (Check < PtrUInt(CodeUpper)) and (opCodeP(Check)^ = ocIncTry);
          end;

        iiScriptMethodName:
          {$IFDEF Delphi}
          PShortString(Dest)^ := UTF8EncodeToShortString(FEmitter.CodePointerName[PCodePos(Param)^]);
          {$ELSE}
          PShortString(Dest)^ := FEmitter.CodePointerName[PCodePos(Param)^];
          {$ENDIF}

        iiCallStack:
          begin
            SkipCalls := PInt32(Param)^;
            if (SkipCalls >= 0) and (SkipCalls <= Integer(FCallStackPos)) then
            begin
              SetLength(StackTraceInfo, Integer(FCallStackPos) - SkipCalls);
              for i := 0 to High(StackTraceInfo) do
              begin
                StackTraceInfo[i].Address := FCallStack[i].Address;
                StackTraceInfo[i].CalledFrom := FCallStack[i].CalledFrom;
              end;

              if (SkipCalls > 0) then
                Pos := FEmitter.DocPosAt(FCallStack[Integer(FCallStackPos) - SkipCalls].CalledFrom - CodeBase)
              else
                Pos := FEmitter.DocPosAt(Code - CodeBase);

              PlpString(Dest)^ := GetStackTrace(FEmitter, StackTraceInfo, Pos);
            end;
          end;
      end;
    end;

    Inc(Code, ocSize + SizeOf(TOC_InterpreterInfo));
  end;

  procedure DoReRaiseException;
  begin
    Inc(Code, ocSize);

    if (not PreviousException.Exists) then
      LapeException(lpeImpossible)
    else
      LapeException(PreviousException.Msg, PreviousException.Loc);
  end;

  procedure DoCatchException;
  begin
    if (FInJump.JumpException <> nil) then
    begin
      PreviousException.Exists := True;

      if IsLapeException(FInJump.JumpException.Obj) then
      begin
        PreviousException.Msg := lpException(FInJump.JumpException.Obj).Error;
        PreviousException.Loc := lpException(FInJump.JumpException.Obj).DocPos;
      end else
      begin
        PreviousException.Msg := FInJump.JumpException.Obj.Message;
        if (FInJump.JumpException.Pos <> nil) then
          PreviousException.Loc := FInJump.JumpException.Pos^;
      end;

      FInJump.JumpException.Obj.Free();

      FreeAndNil(FInJump.JumpException);
    end;

    Inc(Code, ocSize);
  end;

  procedure DoExpandVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    ExpandSize: TStackOffset;
  begin
    ExpandSize := PStackOffset(PtrUInt(Code) + ocSize)^;
    Assert(ExpandSize > 0);
    if NeedMoreVarStack(ExpandSize) then
      ExpandVarStack(ExpandSize);
    Inc(Code, SizeOf(TStackOffset) + ocSize);
  end;

  procedure DoExpandVarAndInit; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    ExpandSize: TStackOffset;
  begin
    ExpandSize := PStackOffset(PtrUInt(Code) + ocSize)^;
    Assert(ExpandSize > 0);
    if NeedMoreVarStack(ExpandSize) then
      ExpandVarStack(ExpandSize);
    FillChar(FVarStack[FVarStackPos], ExpandSize, 0);
    Inc(Code, SizeOf(TStackOffset) + ocSize);
  end;

  procedure DoGrowVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    GrowSize: TStackOffset;
  begin
    GrowSize := PStackOffset(PtrUInt(Code) + ocSize)^;
    Assert(GrowSize > 0);
    if NeedMoreGrowVarStack(GrowSize) then
      GrowVarStack(GrowSize);
    Inc(Code, SizeOf(TStackOffset) + ocSize);
  end;

  procedure DoGrowVarAndInit; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    GrowSize: TStackOffset;
  begin
    GrowSize := PStackOffset(PtrUInt(Code) + ocSize)^;
    Assert(GrowSize > 0);
    if NeedMoreGrowVarStack(GrowSize) then
      GrowVarStack(GrowSize);
    FillChar(FVarStack[FVarStackLen - GrowSize], GrowSize, 0);
    Inc(Code, SizeOf(TStackOffset) + ocSize);
  end;

  procedure DoPopVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    if (FVarStackPos = 0) and (FVarStackIndex > 0) then
    begin
      Dec(FVarStackIndex);
      with FVarStackStack[FVarStackIndex] do
      begin
        FVarStack := Stack;
        FVarStackPos := Pos;
      end;
    end;

    FVarStackLen := FVarStackPos;
    Inc(Code, ocSize);
  end;

  procedure DoJmpVar; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    Target: TCodePos;
  begin
    Target := PCodePos(@FVarStack[FVarStackPos + POC_VarOperand(PtrUInt(Code) + ocSize)^.VOffset])^;
    if (Target = 0) then
      LapeException(lpeInvalidJump);

    FInJump.JumpSafe := PByte(PtrUInt(CodeBase) + Target);
    HandleSafeJump();
  end;

  procedure DoJmpSafe; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    FInJump.JumpSafe := PByte(PtrUInt(CodeBase) + PCodePos(PtrUInt(Code) + ocSize)^);
    HandleSafeJump();
  end;

  procedure DoJmpSafeR; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    FInJump.JumpSafe := PByte(PtrInt(Code) + PCodeOffset(PtrUInt(Code) + ocSize)^);
    HandleSafeJump();
  end;

  procedure DoIncTry; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    if (FTryStackPos >= UInt32(Length(FTryStack))) then
      SetLength(FTryStack, FTryStackPos + FDefTryStackSize);

    with POC_IncTry(PtrUInt(Code) + ocSize)^ do
    begin
      FTryStack[FTryStackPos].Jmp := PByte(PtrInt(Code) + Jmp);
      if (JmpFinally = Try_NoFinally) then
        FTryStack[FTryStackPos].JmpFinally := nil
      else if (JmpFinally = Try_NoExcept) then
        FTryStack[FTryStackPos].JmpFinally := FTryStack[FTryStackPos].Jmp
      else
        FTryStack[FTryStackPos].JmpFinally := PByte(PtrInt(Code) + Int32(JmpFinally) + Jmp);
    end;

    Inc(FTryStackPos);
    Inc(Code, ocSize + SizeOf(TOC_IncTry));
  end;

  procedure DoDecTry; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    Dec(FTryStackPos);
    Inc(Code, ocSize);
  end;

  procedure DoEndTry; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    if (FInJump.JumpException <> nil) then
      HandleException()
    else if (FInJump.JumpSafe <> nil) then
      HandleSafeJump()
    else
      Inc(Code, ocSize);

    PreviousException.Exists := False;
  end;

  procedure DoIncCall(const RecSize: Integer; const Jmp: TCodePos; const ParamSize: TParamSize; const Args: PByte); {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    if (FCallStackPos >= UInt32(Length(FCallStack))) then
      SetLength(FCallStack, FCallStackPos + FDefCallStackSize);

    with FCallStack[FCallStackPos] do
    begin
      {$IFDEF DEBUG_INVOKE}
      WriteLn('[INVOKE] Name=', FEmitter.CodePointerName[Jmp], ' Depth=', FCallStackPos);
      {$ENDIF}

      Address := Jmp;
      CalledFrom := Code;
      JumpBack := PByte(PtrInt(Code) + ocSize + RecSize);
      VarStackP := FVarStackPos;
      PushToVar(ParamSize, Args);

      Jump := FInJump;
      FInJump := InEmptyJump;
      JumpTo(Jmp);
    end;
    Inc(FCallStackPos);
  end;

  procedure DoDecCall; {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    if (FCallStackPos <= 0) then
      Code := @opNone
    else
    begin
      DoPopVar();
      Dec(FCallStackPos);
      with FCallStack[FCallStackPos] do
      begin
        Code := JumpBack;
        FVarStackPos := VarStackP;
        MergeJumps(FInJump, Jump);
      end;
    end;
  end;

  procedure DoDecCall_EndTry; {$IFDEF Lape_Inline}inline;{$ENDIF}
  var
    tmp: TInJump;
  begin
    tmp := FInJump;
    DoDecCall();
    if (tmp.JumpException = FInJump.JumpException) and (FInJump.JumpException <> nil) then
      HandleException()
    else if (tmp.JumpSafe = FInJump.JumpSafe) and (FInJump.JumpSafe <> nil) then
      HandleSafeJump();
  end;

  procedure DoInvokeImportedProc(const RecSize: Integer; const Ptr: Pointer; const Args: PByte); {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    TLapeImportedProc(Ptr)(PParamArray(Args));
    Inc(Code, RecSize + ocSize);
  end;

  procedure DoInvokeImportedFunc(const RecSize: Integer; const Ptr, Res: Pointer; const Args: PByte); {$IFDEF Lape_Inline}inline;{$ENDIF}
  begin
    TLapeImportedFunc(Ptr)(PParamArray(Args), Res);
    Inc(Code, RecSize + ocSize);
  end;

  {$I lpinterpreter_doinvoke.inc}
  {$I lpinterpreter_dojump.inc}
  {$I lpinterpreter_doeval.inc}

var
  StackTrace: lpString;
  GoBack: Boolean;
  i: Integer;
label
  Start;
begin
  FRunning := bTrue;

  Code := PByte(PtrUInt(FEmitter.Code) + InitialJump);
  CodeBase := FEmitter.Code;
  CodeUpper := FEmitter.Code + FEmitter.CodeLen;

  if not FStacksAllocated then
  begin
    SetLength(FTryStack, FDefTryStackSize);
    SetLength(FCallStack, FDefCallStackSize);
    SetLength(FVarStackStack, FDefVarStackStackSize);
    SetLength(FVarStackStack[0].Stack, FDefVarStackSize);

    FStacksAllocated := True;
  end;

  FVarStack := FVarStackStack[0].Stack;
  FVarStackIndex := 0;
  FVarStackLen := Length(InitialVarStack);
  if (FVarStackLen > 0) then
  begin
    if (Length(FVarStack) < FVarStackLen) then
      SetLength(FVarStack, FVarStackLen);
    Move(InitialVarStack[0], FVarStack[0], FVarStackLen);
  end;

  PreviousException.Exists := False;
  PreviousException.Msg := '';
  PreviousException.Loc := NullDocPos;

  FVarStackPos := 0;
  FTryStackPos := 0;
  FCallStackPos := 0;
  FInJump := InEmptyJump;

  try
    Start:
    GoBack := False;

    try
      while (FRunning = bTrue) do
      begin
        {$IFDEF DEBUG_EVALUSAGE}
        if (opCodeP(Code)^ in [ocEval_PtrD_PtrL_PtrR..ocEval_PVarD_PVarL_PVarR]) then
          FDebugEvals.Add(TLapeEvalProc(PPointer(PtrUInt(Code) + ocSize)^), opCodeP(Code)^);
        {$ENDIF}

        {$I lpinterpreter_opcodecase.inc}
      end;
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

        FInJump.JumpException.Pos := ScriptDocPos(Code);
      end;
      FInJump.JumpException.Obj := Exception(AcquireExceptionObject());

      HandleException();
      GoBack := True;
    end;

    if (FRunning = bUnknown) then
    begin
      Sleep(1);
      goto Start;
    end
    else if (FRunning = bFalse) then
    begin
      FRunning := bTrue;
      FInJump.JumpSafe := PByte(PtrUInt(CodeBase) + EndJump);
      HandleSafeJump();
      goto Start;
    end;

    if GoBack then
      goto Start;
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


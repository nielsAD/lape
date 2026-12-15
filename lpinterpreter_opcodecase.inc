{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  This is include directs the opcode to the correct function.
}
{%MainUnit lpinterpreter.pas}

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
  ocJmpSafe: DoJmpSafe();
  ocJmpSafeR: DoJmpSafeR();

  ocIncTry: DoIncTry();
  ocDecTry: DoDecTry();
  ocEndTry: DoEndTry();
  ocCatchException: DoCatchException();
  ocReRaiseException: DoReRaiseException();

  ocDecCall: DoDecCall();
  ocDecCall_EndTry: DoDecCall_EndTry();

  {$I lpinterpreter_invokecase.inc}
  {$I lpinterpreter_jumpcase.inc}
  {$I lpinterpreter_evalcase.inc}

  else
    LapeException(lpeUnknownOC);
end;

{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  Interpreter types and opcodes.
}
unit lpinterpreter_types;

{$I lape.inc}

interface

uses
  Classes, SysUtils,
  lptypes;

{$IFNDEF Lape_SmallCode}
  {$MINENUMSIZE 4} //Better alignment
{$ENDIF}

type
  opCodeP = ^opCode;
  opCode = (
    ocNone,

    ocExceptionMessage,                                        //ExceptionMessage TOC_InterpreterCall
    ocExceptionLocation,                                       //ExceptionLocation TOC_InterpreterCall
    ocCallerAddress,                                           //CallerAddress TOC_InterpreterCall
    ocIsScriptMethod,                                          //IsScriptMethod TOC_InterpreterCall
    ocScriptMethodName,                                        //ScriptMethodName TOC_InterpreterCall
    ocCallStack,                                               //CallStack TOC_InterpreterCall

    ocFrame,                                                   //Frame TOC_Frame
    ocJmpVar,                                                  //JmpVar TOC_VarOperand
    ocJmpSafe,                                                 //JmpSafe TCodePos
    ocJmpSafeR,                                                //JmpSafeR TCodeOffset

    ocIncTry,                                                  //IncTry TCodeOffset UInt32
    ocDecTry,                                                  //DecTry
    ocEndTry,                                                  //EndTry
    ocCatchException,                                          //CatchException
    ocReRaiseException,                                        //ReRaiseException

    ocDecCall,                                                 //DecCall
    ocDecCall_EndTry,                                          //DecCall_EndTry

    {$I lpinterpreter_invokeopcodes.inc}
    {$I lpinterpreter_jumpopcodes.inc}
    {$I lpinterpreter_evalopcodes.inc}
  );

  POC_InterpreterCall = ^TOC_InterpreterCall;
  TOC_InterpreterCall = record
    VOffsetD: TVarStackOffset;
    VOffsetS: TVarStackOffset;
  end;

  POC_VarOperand = ^TOC_VarOperand;
  TOC_VarOperand = record
    VOffset: TVarStackOffset;
  end;

  // Calls skip it: they make the whole frame from its Size and go on after it.
  POC_Frame = ^TOC_Frame;
  TOC_Frame = record
    Size: TStackOffset;
  end;

  POC_IncTry = ^TOC_IncTry;
  TOC_IncTry = record
    Jmp: TCodeOffset;
    JmpFinally: UInt32;
  end;

  {$I lpinterpreter_invokerecords.inc}
  {$I lpinterpreter_jumprecords.inc}
  {$I lpinterpreter_evalrecords.inc}

const
  ocSize = SizeOf(opCode);

  Try_NoFinally: UInt32 = UInt32(-1);
  Try_NoExcept: UInt32 = UInt32(-2);
  EndJump: TCodePos = TCodePos(-1);

implementation

end.


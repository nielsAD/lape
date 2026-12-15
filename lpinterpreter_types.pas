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
    ocHalt,                                                    //Halt
    ocJmpSafeR,                                                //JmpSafeR TCodeOffset

    ocIncTry,                                                  //IncTry TOC_IncTry
    ocEndTry,                                                  //EndTry
    ocReRaiseException,                                        //ReRaiseException

    ocDecCall_EndTry,                                          //DecCall_EndTry

    {$I lpinterpreter_invokeopcodes.inc}
    {$I lpinterpreter_jumpopcodes.inc}
    {$I lpinterpreter_evalopcodes.inc}
  );

  POC_InterpreterCall = ^TOC_InterpreterCall;
  TOC_InterpreterCall = packed record
    Op: opCode;
    VOffsetD: TVarStackOffset;
    VOffsetS: TVarStackOffset;
  end;

  POC_None = ^TOC_None;
  TOC_None = packed record
    Op: opCode;
  end;

  POC_JmpR = ^TOC_JmpR;
  TOC_JmpR = packed record
    Op: opCode;
    Offset: TCodeOffset;
  end;

  POC_VarOperand = ^TOC_VarOperand;
  TOC_VarOperand = packed record
    Op: opCode;
    VOffset: TVarStackOffset;
  end;

  // Calls skip it: they make the whole frame from its Size and go on after it.
  POC_Frame = ^TOC_Frame;
  TOC_Frame = packed record
    Op: opCode;
    Size: TStackOffset;
  end;

  // The parts must be in this order: which one is running is worked out from where the code is.
  POC_IncTry = ^TOC_IncTry;
  TOC_IncTry = packed record
    Op: opCode;
    JmpExcept: TCodeOffset;
    JmpFinally: TCodeOffset;
    JmpEnd: TCodeOffset;
  end;

  {$I lpinterpreter_invokerecords.inc}
  {$I lpinterpreter_jumprecords.inc}
  {$I lpinterpreter_evalrecords.inc}

implementation

end.


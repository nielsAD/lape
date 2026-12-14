{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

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
    ocGetInterpreterInfo,                                      //GetInterpreterInfo TOC_InterpreterInfo
    ocExpandVar,                                               //ExpandVar TStackOffset
    ocExpandVarAndInit,                                        //ExpandVarAndInit TStackOffset
    ocGrowVar,                                                 //GrowVar TStackOffset
    ocGrowVarAndInit,                                          //GrowVarAndInit TStackOffset
    ocPopVar,                                                  //PopVar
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

  // What GetInterpreterInfo writes to its result variable
  EInterpreterInfo = (
    iiExceptionMessage,  // string: message of the exception being handled
    iiExceptionLocation, // PDocPos: where the exception being handled was raised
    iiCallerLocation,    // PDocPos: where the current method was called from
    iiCallerAddress,     // Pointer: the method that called the current method
    iiIsScriptMethod,    // EvalBool: if the code position in Param starts a script method
    iiScriptMethodName,  // ShortString: name of the script method at the code position in Param
    iiCallStack          // string: stack trace, skipping the number of calls in Param (Int32)
  );

  // Variables in the frame: GetInterpreterInfo writes Kind to VOffsetD, reading VOffsetS when Kind takes a param
  POC_InterpreterInfo = ^TOC_InterpreterInfo;
  TOC_InterpreterInfo = record
    Kind: EInterpreterInfo;
    VOffsetD: TVarStackOffset;
    VOffsetS: TVarStackOffset;
  end;

  POC_VarOperand = ^TOC_VarOperand;
  TOC_VarOperand = record
    VOffset: TVarStackOffset;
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
  ocSize = SizeOf(opCode) {$IFDEF Lape_EmitPos}+SizeOf(Pointer){$ENDIF};

  Try_NoFinally: UInt32 = UInt32(-1);
  Try_NoExcept: UInt32 = UInt32(-2);
  EndJump: TCodePos = TCodePos(-1);

implementation

end.


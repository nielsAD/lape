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

    ocIncCall_Var,                                             //IncCall_Var TVarStackOffset TParamSize TVarStackOffset
    ocIncCall_PVar,                                            //IncCall_PVar TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocIncCall_Ptr,                                             //IncCall_Ptr Pointer TParamSize TVarStackOffset

    ocInvokeImported_Var,                                      //InvokeImported_Var TVarStackOffset TParamSize TVarStackOffset
    ocInvokeImported_PVar,                                     //InvokeImported_PVar TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocInvokeImported_Ptr,                                      //InvokeImported_Ptr Pointer TParamSize TVarStackOffset

    ocInvokeImported_Var_Var,                                  //InvokeImported_Var_Var TVarStackOffset TVarStackOffset TParamSize TVarStackOffset
    ocInvokeImported_Var_PVar,                                 //InvokeImported_Var_PVar TVarStackOffset TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocInvokeImported_Var_Ptr,                                  //InvokeImported_Var_Ptr TVarStackOffset Pointer TParamSize TVarStackOffset

    ocInvokeImported_PVar_Var,                                 //InvokeImported_PVar_Var TVarStackOffset TPointerOffset TVarStackOffset TParamSize TVarStackOffset
    ocInvokeImported_PVar_PVar,                                //InvokeImported_PVar_PVar TVarStackOffset TPointerOffset TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocInvokeImported_PVar_Ptr,                                 //InvokeImported_PVar_Ptr TVarStackOffset TPointerOffset Pointer TParamSize TVarStackOffset

    ocInvokeImported_Ptr_Var,                                  //InvokeImported_Ptr_Var Pointer TVarStackOffset TParamSize TVarStackOffset
    ocInvokeImported_Ptr_PVar,                                 //InvokeImported_Ptr_PVar Pointer TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocInvokeImported_Ptr_Ptr,                                  //InvokeImported_Ptr_Ptr Pointer Pointer TParamSize TVarStackOffset
    ocJmpR,                                                    //JmpR TCodeOffset

    //jump relative if
    ocJmpRIf_Var,                                              //JmpRIf_Var TCodeOffset TVarStackOffset
    ocJmpRIf_Ptr,                                              //JmpRIf_Ptr TCodeOffset Pointer
    ocJmpRIf_PVar,                                             //JmpRIf_PVar TCodeOffset TVarStackOffset TPointerOffset

    //jump relative if not
    ocJmpRIfNot_Var,                                           //JmpRIfNot_Var TCodeOffset TVarStackOffset
    ocJmpRIfNot_Ptr,                                           //JmpRIfNot_Ptr TCodeOffset Pointer
    ocJmpRIfNot_PVar,                                          //JmpRIfNot_PVar TCodeOffset TVarStackOffset TPointerOffset
    ocEval_PtrD_PtrL_PtrR,
    ocEval_PtrD_PtrL_VarR,
    ocEval_PtrD_PtrL_PVarR,
    ocEval_PtrD_VarL_PtrR,
    ocEval_PtrD_VarL_VarR,
    ocEval_PtrD_VarL_PVarR,
    ocEval_PtrD_PVarL_PtrR,
    ocEval_PtrD_PVarL_VarR,
    ocEval_PtrD_PVarL_PVarR,
    ocEval_VarD_PtrL_PtrR,
    ocEval_VarD_PtrL_VarR,
    ocEval_VarD_PtrL_PVarR,
    ocEval_VarD_VarL_PtrR,
    ocEval_VarD_VarL_VarR,
    ocEval_VarD_VarL_PVarR,
    ocEval_VarD_PVarL_PtrR,
    ocEval_VarD_PVarL_VarR,
    ocEval_VarD_PVarL_PVarR,
    ocEval_PVarD_PtrL_PtrR,
    ocEval_PVarD_PtrL_VarR,
    ocEval_PVarD_PtrL_PVarR,
    ocEval_PVarD_VarL_PtrR,
    ocEval_PVarD_VarL_VarR,
    ocEval_PVarD_VarL_PVarR,
    ocEval_PVarD_PVarL_PtrR,
    ocEval_PVarD_PVarL_VarR,
    ocEval_PVarD_PVarL_PVarR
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

  POC_Invoke_Var = ^TOC_Invoke_Var;
  TOC_Invoke_Var = packed record
    Op: opCode;
    VOffset: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_PVar = ^TOC_Invoke_PVar;
  TOC_Invoke_PVar = packed record
    Op: opCode;
    VOffset: TVarStackOffset;
    POffset: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_Ptr = ^TOC_Invoke_Ptr;
  TOC_Invoke_Ptr = packed record
    Op: opCode;
    Ptr: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_Var_Var = ^TOC_Invoke_Var_Var;
  TOC_Invoke_Var_Var = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    VOffsetD: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_Var_PVar = ^TOC_Invoke_Var_PVar;
  TOC_Invoke_Var_PVar = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_Var_Ptr = ^TOC_Invoke_Var_Ptr;
  TOC_Invoke_Var_Ptr = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_PVar_Var = ^TOC_Invoke_PVar_Var;
  TOC_Invoke_PVar_Var = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    POffsetS: TPointerOffset;
    VOffsetD: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_PVar_PVar = ^TOC_Invoke_PVar_PVar;
  TOC_Invoke_PVar_PVar = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    POffsetS: TPointerOffset;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_PVar_Ptr = ^TOC_Invoke_PVar_Ptr;
  TOC_Invoke_PVar_Ptr = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    POffsetS: TPointerOffset;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_Ptr_Var = ^TOC_Invoke_Ptr_Var;
  TOC_Invoke_Ptr_Var = packed record
    Op: opCode;
    PtrS: Pointer;
    VOffsetD: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_Ptr_PVar = ^TOC_Invoke_Ptr_PVar;
  TOC_Invoke_Ptr_PVar = packed record
    Op: opCode;
    PtrS: Pointer;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Invoke_Ptr_Ptr = ^TOC_Invoke_Ptr_Ptr;
  TOC_Invoke_Ptr_Ptr = packed record
    Op: opCode;
    PtrS: Pointer;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Jmp_Var = ^TOC_Jmp_Var;
  TOC_Jmp_Var = packed record
    Op: opCode;
    Target: TCodePos;
    VarStackOffset: TVarStackOffset;
  end;

  POC_Jmp_Ptr = ^TOC_Jmp_Ptr;
  TOC_Jmp_Ptr = packed record
    Op: opCode;
    Target: TCodePos;
    Ptr: Pointer;
  end;

  POC_Jmp_PVar = ^TOC_Jmp_PVar;
  TOC_Jmp_PVar = packed record
    Op: opCode;
    Target: TCodePos;
    VarStackOffset: TVarStackOffset;
    PointerOffset: TPointerOffset;
  end;

  POC_JmpR_Var = ^TOC_JmpR_Var;
  TOC_JmpR_Var = packed record
    Op: opCode;
    Offset: TCodeOffset;
    VarStackOffset: TVarStackOffset;
  end;

  POC_JmpR_Ptr = ^TOC_JmpR_Ptr;
  TOC_JmpR_Ptr = packed record
    Op: opCode;
    Offset: TCodeOffset;
    Ptr: Pointer;
  end;

  POC_JmpR_PVar = ^TOC_JmpR_PVar;
  TOC_JmpR_PVar = packed record
    Op: opCode;
    Offset: TCodeOffset;
    VarStackOffset: TVarStackOffset;
    PointerOffset: TPointerOffset;
  end;

  POC_Eval__PtrD_PtrL_PtrR = ^TOC_Eval__PtrD_PtrL_PtrR;
  TOC_Eval__PtrD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD, PtrL, PtrR: Pointer;
  end;

  POC_Eval__PtrD_PtrL_VarR = ^TOC_Eval__PtrD_PtrL_VarR;
  TOC_Eval__PtrD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD, PtrL: Pointer;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval__PtrD_PtrL_PVarR = ^TOC_Eval__PtrD_PtrL_PVarR;
  TOC_Eval__PtrD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD, PtrL: Pointer;
    VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__PtrD_VarL_PtrR = ^TOC_Eval__PtrD_VarL_PtrR;
  TOC_Eval__PtrD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    PtrR: Pointer;
  end;

  POC_Eval__PtrD_VarL_VarR = ^TOC_Eval__PtrD_VarL_VarR;
  TOC_Eval__PtrD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL, VOffsetR: TVarStackOffset;
  end;

  POC_Eval__PtrD_VarL_PVarR = ^TOC_Eval__PtrD_VarL_PVarR;
  TOC_Eval__PtrD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL, VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__PtrD_PVarL_PtrR = ^TOC_Eval__PtrD_PVarL_PtrR;
  TOC_Eval__PtrD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval__PtrD_PVarL_VarR = ^TOC_Eval__PtrD_PVarL_VarR;
  TOC_Eval__PtrD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval__PtrD_PVarL_PVarR = ^TOC_Eval__PtrD_PVarL_PVarR;
  TOC_Eval__PtrD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__VarD_PtrL_PtrR = ^TOC_Eval__VarD_PtrL_PtrR;
  TOC_Eval__VarD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PtrL, PtrR: Pointer;
  end;

  POC_Eval__VarD_PtrL_VarR = ^TOC_Eval__VarD_PtrL_VarR;
  TOC_Eval__VarD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval__VarD_PtrL_PVarR = ^TOC_Eval__VarD_PtrL_PVarR;
  TOC_Eval__VarD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__VarD_VarL_PtrR = ^TOC_Eval__VarD_VarL_PtrR;
  TOC_Eval__VarD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    PtrR: Pointer;
  end;

  POC_Eval__VarD_VarL_VarR = ^TOC_Eval__VarD_VarL_VarR;
  TOC_Eval__VarD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL, VOffsetR: TVarStackOffset;
  end;

  POC_Eval__VarD_VarL_PVarR = ^TOC_Eval__VarD_VarL_PVarR;
  TOC_Eval__VarD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL, VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__VarD_PVarL_PtrR = ^TOC_Eval__VarD_PVarL_PtrR;
  TOC_Eval__VarD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval__VarD_PVarL_VarR = ^TOC_Eval__VarD_PVarL_VarR;
  TOC_Eval__VarD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval__VarD_PVarL_PVarR = ^TOC_Eval__VarD_PVarL_PVarR;
  TOC_Eval__VarD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__PVarD_PtrL_PtrR = ^TOC_Eval__PVarD_PtrL_PtrR;
  TOC_Eval__PVarD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    PtrL, PtrR: Pointer;
  end;

  POC_Eval__PVarD_PtrL_VarR = ^TOC_Eval__PVarD_PtrL_VarR;
  TOC_Eval__PVarD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval__PVarD_PtrL_PVarR = ^TOC_Eval__PVarD_PtrL_PVarR;
  TOC_Eval__PVarD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__PVarD_VarL_PtrR = ^TOC_Eval__PVarD_VarL_PtrR;
  TOC_Eval__PVarD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    VOffsetL: TVarStackOffset;
    PtrR: Pointer;
  end;

  POC_Eval__PVarD_VarL_VarR = ^TOC_Eval__PVarD_VarL_VarR;
  TOC_Eval__PVarD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    VOffsetL, VOffsetR: TVarStackOffset;
  end;

  POC_Eval__PVarD_VarL_PVarR = ^TOC_Eval__PVarD_VarL_PVarR;
  TOC_Eval__PVarD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    VOffsetL, VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

  POC_Eval__PVarD_PVarL_PtrR = ^TOC_Eval__PVarD_PVarL_PtrR;
  TOC_Eval__PVarD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval__PVarD_PVarL_VarR = ^TOC_Eval__PVarD_PVarL_VarR;
  TOC_Eval__PVarD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval__PVarD_PVarL_PVarR = ^TOC_Eval__PVarD_PVarL_PVarR;
  TOC_Eval__PVarD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PDestOffset: TPointerOffset;
    VOffsetL: TVarStackOffset;
    PLeftOffset: TPointerOffset;
    VOffsetR: TVarStackOffset;
    PRightOffset: TPointerOffset;
  end;

implementation

end.


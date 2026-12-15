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

    ocReturn,                                                  //Return

    ocCallScript_Var,                                          //CallScript_Var TVarStackOffset TParamSize TVarStackOffset
    ocCallScript_PVar,                                         //CallScript_PVar TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocCallScript_Ptr,                                          //CallScript_Ptr Pointer TParamSize TVarStackOffset

    ocCallImported_Var,                                        //CallImported_Var TVarStackOffset TParamSize TVarStackOffset
    ocCallImported_PVar,                                       //CallImported_PVar TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocCallImported_Ptr,                                        //CallImported_Ptr Pointer TParamSize TVarStackOffset

    ocCallImported_Var_Var,                                    //CallImported_Var_Var TVarStackOffset TVarStackOffset TParamSize TVarStackOffset
    ocCallImported_Var_PVar,                                   //CallImported_Var_PVar TVarStackOffset TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocCallImported_Var_Ptr,                                    //CallImported_Var_Ptr TVarStackOffset Pointer TParamSize TVarStackOffset

    ocCallImported_PVar_Var,                                   //CallImported_PVar_Var TVarStackOffset TPointerOffset TVarStackOffset TParamSize TVarStackOffset
    ocCallImported_PVar_PVar,                                  //CallImported_PVar_PVar TVarStackOffset TPointerOffset TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocCallImported_PVar_Ptr,                                   //CallImported_PVar_Ptr TVarStackOffset TPointerOffset Pointer TParamSize TVarStackOffset

    ocCallImported_Ptr_Var,                                    //CallImported_Ptr_Var Pointer TVarStackOffset TParamSize TVarStackOffset
    ocCallImported_Ptr_PVar,                                   //CallImported_Ptr_PVar Pointer TVarStackOffset TPointerOffset TParamSize TVarStackOffset
    ocCallImported_Ptr_Ptr,                                    //CallImported_Ptr_Ptr Pointer Pointer TParamSize TVarStackOffset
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

  POC_Call_Var = ^TOC_Call_Var;
  TOC_Call_Var = packed record
    Op: opCode;
    VOffset: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_PVar = ^TOC_Call_PVar;
  TOC_Call_PVar = packed record
    Op: opCode;
    VOffset: TVarStackOffset;
    POffset: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_Ptr = ^TOC_Call_Ptr;
  TOC_Call_Ptr = packed record
    Op: opCode;
    Ptr: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_Var_Var = ^TOC_Call_Var_Var;
  TOC_Call_Var_Var = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    VOffsetD: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_Var_PVar = ^TOC_Call_Var_PVar;
  TOC_Call_Var_PVar = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_Var_Ptr = ^TOC_Call_Var_Ptr;
  TOC_Call_Var_Ptr = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_PVar_Var = ^TOC_Call_PVar_Var;
  TOC_Call_PVar_Var = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    POffsetS: TPointerOffset;
    VOffsetD: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_PVar_PVar = ^TOC_Call_PVar_PVar;
  TOC_Call_PVar_PVar = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    POffsetS: TPointerOffset;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_PVar_Ptr = ^TOC_Call_PVar_Ptr;
  TOC_Call_PVar_Ptr = packed record
    Op: opCode;
    VOffsetS: TVarStackOffset;
    POffsetS: TPointerOffset;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_Ptr_Var = ^TOC_Call_Ptr_Var;
  TOC_Call_Ptr_Var = packed record
    Op: opCode;
    PtrS: Pointer;
    VOffsetD: TVarStackOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_Ptr_PVar = ^TOC_Call_Ptr_PVar;
  TOC_Call_Ptr_PVar = packed record
    Op: opCode;
    PtrS: Pointer;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_Call_Ptr_Ptr = ^TOC_Call_Ptr_Ptr;
  TOC_Call_Ptr_Ptr = packed record
    Op: opCode;
    PtrS: Pointer;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TVarStackOffset;
  end;

  POC_JmpR_Var = ^TOC_JmpR_Var;
  TOC_JmpR_Var = packed record
    Op: opCode;
    Offset: TCodeOffset;
    VOffset: TVarStackOffset;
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
    VOffset: TVarStackOffset;
    POffset: TPointerOffset;
  end;

  POC_Eval_PtrD_PtrL_PtrR = ^TOC_Eval_PtrD_PtrL_PtrR;
  TOC_Eval_PtrD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD, PtrL, PtrR: Pointer;
  end;

  POC_Eval_PtrD_PtrL_VarR = ^TOC_Eval_PtrD_PtrL_VarR;
  TOC_Eval_PtrD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD, PtrL: Pointer;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval_PtrD_PtrL_PVarR = ^TOC_Eval_PtrD_PtrL_PVarR;
  TOC_Eval_PtrD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD, PtrL: Pointer;
    VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PtrD_VarL_PtrR = ^TOC_Eval_PtrD_VarL_PtrR;
  TOC_Eval_PtrD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PtrD_VarL_VarR = ^TOC_Eval_PtrD_VarL_VarR;
  TOC_Eval_PtrD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL, VOffsetR: TVarStackOffset;
  end;

  POC_Eval_PtrD_VarL_PVarR = ^TOC_Eval_PtrD_VarL_PVarR;
  TOC_Eval_PtrD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL, VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PtrD_PVarL_PtrR = ^TOC_Eval_PtrD_PVarL_PtrR;
  TOC_Eval_PtrD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PtrD_PVarL_VarR = ^TOC_Eval_PtrD_PVarL_VarR;
  TOC_Eval_PtrD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval_PtrD_PVarL_PVarR = ^TOC_Eval_PtrD_PVarL_PVarR;
  TOC_Eval_PtrD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_VarD_PtrL_PtrR = ^TOC_Eval_VarD_PtrL_PtrR;
  TOC_Eval_VarD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PtrL, PtrR: Pointer;
  end;

  POC_Eval_VarD_PtrL_VarR = ^TOC_Eval_VarD_PtrL_VarR;
  TOC_Eval_VarD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval_VarD_PtrL_PVarR = ^TOC_Eval_VarD_PtrL_PVarR;
  TOC_Eval_VarD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_VarD_VarL_PtrR = ^TOC_Eval_VarD_VarL_PtrR;
  TOC_Eval_VarD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    PtrR: Pointer;
  end;

  POC_Eval_VarD_VarL_VarR = ^TOC_Eval_VarD_VarL_VarR;
  TOC_Eval_VarD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL, VOffsetR: TVarStackOffset;
  end;

  POC_Eval_VarD_VarL_PVarR = ^TOC_Eval_VarD_VarL_PVarR;
  TOC_Eval_VarD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL, VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_VarD_PVarL_PtrR = ^TOC_Eval_VarD_PVarL_PtrR;
  TOC_Eval_VarD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval_VarD_PVarL_VarR = ^TOC_Eval_VarD_PVarL_VarR;
  TOC_Eval_VarD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval_VarD_PVarL_PVarR = ^TOC_Eval_VarD_PVarL_PVarR;
  TOC_Eval_VarD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PVarD_PtrL_PtrR = ^TOC_Eval_PVarD_PtrL_PtrR;
  TOC_Eval_PVarD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    PtrL, PtrR: Pointer;
  end;

  POC_Eval_PVarD_PtrL_VarR = ^TOC_Eval_PVarD_PtrL_VarR;
  TOC_Eval_PVarD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval_PVarD_PtrL_PVarR = ^TOC_Eval_PVarD_PtrL_PVarR;
  TOC_Eval_PVarD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    PtrL: Pointer;
    VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PVarD_VarL_PtrR = ^TOC_Eval_PVarD_VarL_PtrR;
  TOC_Eval_PVarD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TVarStackOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PVarD_VarL_VarR = ^TOC_Eval_PVarD_VarL_VarR;
  TOC_Eval_PVarD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    VOffsetL, VOffsetR: TVarStackOffset;
  end;

  POC_Eval_PVarD_VarL_PVarR = ^TOC_Eval_PVarD_VarL_PVarR;
  TOC_Eval_PVarD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    VOffsetL, VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PVarD_PVarL_PtrR = ^TOC_Eval_PVarD_PVarL_PtrR;
  TOC_Eval_PVarD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PVarD_PVarL_VarR = ^TOC_Eval_PVarD_PVarL_VarR;
  TOC_Eval_PVarD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TVarStackOffset;
  end;

  POC_Eval_PVarD_PVarL_PVarR = ^TOC_Eval_PVarD_PVarL_PVarR;
  TOC_Eval_PVarD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TVarStackOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TVarStackOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TVarStackOffset;
    POffsetR: TPointerOffset;
  end;

implementation

end.


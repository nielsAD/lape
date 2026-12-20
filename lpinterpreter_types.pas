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

type
  POpCode = ^opCode;
  opCode = (
    ocNone,

    ocExceptionMessage,                                        //ExceptionMessage TOC_InterpreterCall
    ocExceptionLocation,                                       //ExceptionLocation TOC_InterpreterCall
    ocCallerAddress,                                           //CallerAddress TOC_InterpreterCall
    ocIsScriptMethod,                                          //IsScriptMethod TOC_InterpreterCall
    ocScriptMethodName,                                        //ScriptMethodName TOC_InterpreterCall
    ocCallStack,                                               //CallStack TOC_InterpreterCall

    ocFrame,                                                   //Frame TOC_Frame
    ocJmpVar,                                                  //JmpVar TOC_JmpVar
    ocHalt,                                                    //Halt
    ocJmpSafeR,                                                //JmpSafeR TCodeOffset

    ocEnterTry,                                                //EnterTry TOC_EnterTry
    ocEndExcept,                                               //EndExcept
    ocEndTry,                                                  //EndTry
    ocReRaiseException,                                        //ReRaiseException

    ocReturn,                                                  //Return
    ocReturnNoTry,                                             //ReturnNoTry

    ocCallScript_Var,                                          //CallScript_Var TFrameOffset TParamSize TFrameOffset
    ocCallScript_PVar,                                         //CallScript_PVar TFrameOffset TPointerOffset TParamSize TFrameOffset
    ocCallScript_Ptr,                                          //CallScript_Ptr Pointer TParamSize TFrameOffset

    ocCallImported_Var,                                        //CallImported_Var TFrameOffset TParamSize TFrameOffset
    ocCallImported_PVar,                                       //CallImported_PVar TFrameOffset TPointerOffset TParamSize TFrameOffset
    ocCallImported_Ptr,                                        //CallImported_Ptr Pointer TParamSize TFrameOffset

    ocCallImported_Var_Var,                                    //CallImported_Var_Var TFrameOffset TFrameOffset TParamSize TFrameOffset
    ocCallImported_Var_PVar,                                   //CallImported_Var_PVar TFrameOffset TFrameOffset TPointerOffset TParamSize TFrameOffset
    ocCallImported_Var_Ptr,                                    //CallImported_Var_Ptr TFrameOffset Pointer TParamSize TFrameOffset

    ocCallImported_PVar_Var,                                   //CallImported_PVar_Var TFrameOffset TPointerOffset TFrameOffset TParamSize TFrameOffset
    ocCallImported_PVar_PVar,                                  //CallImported_PVar_PVar TFrameOffset TPointerOffset TFrameOffset TPointerOffset TParamSize TFrameOffset
    ocCallImported_PVar_Ptr,                                   //CallImported_PVar_Ptr TFrameOffset TPointerOffset Pointer TParamSize TFrameOffset

    ocCallImported_Ptr_Var,                                    //CallImported_Ptr_Var Pointer TFrameOffset TParamSize TFrameOffset
    ocCallImported_Ptr_PVar,                                   //CallImported_Ptr_PVar Pointer TFrameOffset TPointerOffset TParamSize TFrameOffset
    ocCallImported_Ptr_Ptr,                                    //CallImported_Ptr_Ptr Pointer Pointer TParamSize TFrameOffset
    ocJmpR,                                                    //JmpR TCodeOffset

    //jump relative if
    ocJmpRIf_Var,                                              //JmpRIf_Var TCodeOffset TFrameOffset
    ocJmpRIf_Ptr,                                              //JmpRIf_Ptr TCodeOffset Pointer
    ocJmpRIf_PVar,                                             //JmpRIf_PVar TCodeOffset TFrameOffset TPointerOffset

    //jump relative if not
    ocJmpRIfNot_Var,                                           //JmpRIfNot_Var TCodeOffset TFrameOffset
    ocJmpRIfNot_Ptr,                                           //JmpRIfNot_Ptr TCodeOffset Pointer
    ocJmpRIfNot_PVar,                                          //JmpRIfNot_PVar TCodeOffset TFrameOffset TPointerOffset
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
    VOffsetD: TFrameOffset;
    VOffsetS: TFrameOffset;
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

  POC_JmpVar = ^TOC_JmpVar;
  TOC_JmpVar = packed record
    Op: opCode;
    VOffset: TFrameOffset;
  end;

  // Calls skip it: they make the whole frame from its Size and go on after it.
  // JmpFinally and JmpEnd are the method's own try, from the Frame. Both are 0 when it has nothing to finalize: it
  // then gets no try and ends with ReturnNoTry.
  POC_Frame = ^TOC_Frame;
  TOC_Frame = packed record
    Op: opCode;
    Size: TStackOffset;
    JmpFinally: TCodeOffset;
    JmpEnd: TCodeOffset;
  end;

  // The parts must be in this order: which one is running is worked out from where the code is.
  POC_EnterTry = ^TOC_EnterTry;
  TOC_EnterTry = packed record
    Op: opCode;
    JmpExcept: TCodeOffset;
    JmpFinally: TCodeOffset;
    JmpEnd: TCodeOffset;
  end;

  POC_Call_Var = ^TOC_Call_Var;
  TOC_Call_Var = packed record
    Op: opCode;
    VOffset: TFrameOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_PVar = ^TOC_Call_PVar;
  TOC_Call_PVar = packed record
    Op: opCode;
    VOffset: TFrameOffset;
    POffset: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_Ptr = ^TOC_Call_Ptr;
  TOC_Call_Ptr = packed record
    Op: opCode;
    Ptr: Pointer;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_Var_Var = ^TOC_Call_Var_Var;
  TOC_Call_Var_Var = packed record
    Op: opCode;
    VOffsetS: TFrameOffset;
    VOffsetD: TFrameOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_Var_PVar = ^TOC_Call_Var_PVar;
  TOC_Call_Var_PVar = packed record
    Op: opCode;
    VOffsetS: TFrameOffset;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_Var_Ptr = ^TOC_Call_Var_Ptr;
  TOC_Call_Var_Ptr = packed record
    Op: opCode;
    VOffsetS: TFrameOffset;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_PVar_Var = ^TOC_Call_PVar_Var;
  TOC_Call_PVar_Var = packed record
    Op: opCode;
    VOffsetS: TFrameOffset;
    POffsetS: TPointerOffset;
    VOffsetD: TFrameOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_PVar_PVar = ^TOC_Call_PVar_PVar;
  TOC_Call_PVar_PVar = packed record
    Op: opCode;
    VOffsetS: TFrameOffset;
    POffsetS: TPointerOffset;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_PVar_Ptr = ^TOC_Call_PVar_Ptr;
  TOC_Call_PVar_Ptr = packed record
    Op: opCode;
    VOffsetS: TFrameOffset;
    POffsetS: TPointerOffset;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_Ptr_Var = ^TOC_Call_Ptr_Var;
  TOC_Call_Ptr_Var = packed record
    Op: opCode;
    PtrS: Pointer;
    VOffsetD: TFrameOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_Ptr_PVar = ^TOC_Call_Ptr_PVar;
  TOC_Call_Ptr_PVar = packed record
    Op: opCode;
    PtrS: Pointer;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_Call_Ptr_Ptr = ^TOC_Call_Ptr_Ptr;
  TOC_Call_Ptr_Ptr = packed record
    Op: opCode;
    PtrS: Pointer;
    PtrD: Pointer;
    ParamSize: TParamSize;
    AOffset: TFrameOffset;
  end;

  POC_JmpR_Var = ^TOC_JmpR_Var;
  TOC_JmpR_Var = packed record
    Op: opCode;
    Offset: TCodeOffset;
    VOffset: TFrameOffset;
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
    VOffset: TFrameOffset;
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
    VOffsetR: TFrameOffset;
  end;

  POC_Eval_PtrD_PtrL_PVarR = ^TOC_Eval_PtrD_PtrL_PVarR;
  TOC_Eval_PtrD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD, PtrL: Pointer;
    VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PtrD_VarL_PtrR = ^TOC_Eval_PtrD_VarL_PtrR;
  TOC_Eval_PtrD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TFrameOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PtrD_VarL_VarR = ^TOC_Eval_PtrD_VarL_VarR;
  TOC_Eval_PtrD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL, VOffsetR: TFrameOffset;
  end;

  POC_Eval_PtrD_VarL_PVarR = ^TOC_Eval_PtrD_VarL_PVarR;
  TOC_Eval_PtrD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL, VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PtrD_PVarL_PtrR = ^TOC_Eval_PtrD_PVarL_PtrR;
  TOC_Eval_PtrD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PtrD_PVarL_VarR = ^TOC_Eval_PtrD_PVarL_VarR;
  TOC_Eval_PtrD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TFrameOffset;
  end;

  POC_Eval_PtrD_PVarL_PVarR = ^TOC_Eval_PtrD_PVarL_PVarR;
  TOC_Eval_PtrD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    PtrD: Pointer;
    VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_VarD_PtrL_PtrR = ^TOC_Eval_VarD_PtrL_PtrR;
  TOC_Eval_VarD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    PtrL, PtrR: Pointer;
  end;

  POC_Eval_VarD_PtrL_VarR = ^TOC_Eval_VarD_PtrL_VarR;
  TOC_Eval_VarD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    PtrL: Pointer;
    VOffsetR: TFrameOffset;
  end;

  POC_Eval_VarD_PtrL_PVarR = ^TOC_Eval_VarD_PtrL_PVarR;
  TOC_Eval_VarD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    PtrL: Pointer;
    VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_VarD_VarL_PtrR = ^TOC_Eval_VarD_VarL_PtrR;
  TOC_Eval_VarD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TFrameOffset;
    PtrR: Pointer;
  end;

  POC_Eval_VarD_VarL_VarR = ^TOC_Eval_VarD_VarL_VarR;
  TOC_Eval_VarD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL, VOffsetR: TFrameOffset;
  end;

  POC_Eval_VarD_VarL_PVarR = ^TOC_Eval_VarD_VarL_PVarR;
  TOC_Eval_VarD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL, VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_VarD_PVarL_PtrR = ^TOC_Eval_VarD_PVarL_PtrR;
  TOC_Eval_VarD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval_VarD_PVarL_VarR = ^TOC_Eval_VarD_PVarL_VarR;
  TOC_Eval_VarD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TFrameOffset;
  end;

  POC_Eval_VarD_PVarL_PVarR = ^TOC_Eval_VarD_PVarL_PVarR;
  TOC_Eval_VarD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD, VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PVarD_PtrL_PtrR = ^TOC_Eval_PVarD_PtrL_PtrR;
  TOC_Eval_PVarD_PtrL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    PtrL, PtrR: Pointer;
  end;

  POC_Eval_PVarD_PtrL_VarR = ^TOC_Eval_PVarD_PtrL_VarR;
  TOC_Eval_PVarD_PtrL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    PtrL: Pointer;
    VOffsetR: TFrameOffset;
  end;

  POC_Eval_PVarD_PtrL_PVarR = ^TOC_Eval_PVarD_PtrL_PVarR;
  TOC_Eval_PVarD_PtrL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    PtrL: Pointer;
    VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PVarD_VarL_PtrR = ^TOC_Eval_PVarD_VarL_PtrR;
  TOC_Eval_PVarD_VarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TFrameOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PVarD_VarL_VarR = ^TOC_Eval_PVarD_VarL_VarR;
  TOC_Eval_PVarD_VarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    VOffsetL, VOffsetR: TFrameOffset;
  end;

  POC_Eval_PVarD_VarL_PVarR = ^TOC_Eval_PVarD_VarL_PVarR;
  TOC_Eval_PVarD_VarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    VOffsetL, VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

  POC_Eval_PVarD_PVarL_PtrR = ^TOC_Eval_PVarD_PVarL_PtrR;
  TOC_Eval_PVarD_PVarL_PtrR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    PtrR: Pointer;
  end;

  POC_Eval_PVarD_PVarL_VarR = ^TOC_Eval_PVarD_PVarL_VarR;
  TOC_Eval_PVarD_PVarL_VarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TFrameOffset;
  end;

  POC_Eval_PVarD_PVarL_PVarR = ^TOC_Eval_PVarD_PVarL_PVarR;
  TOC_Eval_PVarD_PVarL_PVarR = packed record
    Op: opCode;
    Proc: TLapeEvalProc;
    VOffsetD: TFrameOffset;
    POffsetD: TPointerOffset;
    VOffsetL: TFrameOffset;
    POffsetL: TPointerOffset;
    VOffsetR: TFrameOffset;
    POffsetR: TPointerOffset;
  end;

implementation

end.


{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  These are the evaluation related records for the bytecode.
}
{%MainUnit lpinterpreter.pas}

POC_Eval__PtrD_PtrL_PtrR = ^TOC_Eval__PtrD_PtrL_PtrR;
TOC_Eval__PtrD_PtrL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD, PtrL, PtrR: Pointer; end;
POC_Eval__PtrD_PtrL_VarR = ^TOC_Eval__PtrD_PtrL_VarR;
TOC_Eval__PtrD_PtrL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD, PtrL: Pointer; VOffsetR: TVarStackOffset; end;
POC_Eval__PtrD_PtrL_PVarR = ^TOC_Eval__PtrD_PtrL_PVarR;
TOC_Eval__PtrD_PtrL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD, PtrL: Pointer; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PtrD_VarL_PtrR = ^TOC_Eval__PtrD_VarL_PtrR;
TOC_Eval__PtrD_VarL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PtrR: Pointer; end;
POC_Eval__PtrD_VarL_VarR = ^TOC_Eval__PtrD_VarL_VarR;
TOC_Eval__PtrD_VarL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL, VOffsetR: TVarStackOffset; end;
POC_Eval__PtrD_VarL_PVarR = ^TOC_Eval__PtrD_VarL_PVarR;
TOC_Eval__PtrD_VarL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL, VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PtrD_PVarL_PtrR = ^TOC_Eval__PtrD_PVarL_PtrR;
TOC_Eval__PtrD_PVarL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; PtrR: Pointer; end;
POC_Eval__PtrD_PVarL_VarR = ^TOC_Eval__PtrD_PVarL_VarR;
TOC_Eval__PtrD_PVarL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; end;
POC_Eval__PtrD_PVarL_PVarR = ^TOC_Eval__PtrD_PVarL_PVarR;
TOC_Eval__PtrD_PVarL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__VarD_PtrL_PtrR = ^TOC_Eval__VarD_PtrL_PtrR;
TOC_Eval__VarD_PtrL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PtrL, PtrR: Pointer; end;
POC_Eval__VarD_PtrL_VarR = ^TOC_Eval__VarD_PtrL_VarR;
TOC_Eval__VarD_PtrL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; end;
POC_Eval__VarD_PtrL_PVarR = ^TOC_Eval__VarD_PtrL_PVarR;
TOC_Eval__VarD_PtrL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__VarD_VarL_PtrR = ^TOC_Eval__VarD_VarL_PtrR;
TOC_Eval__VarD_VarL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PtrR: Pointer; end;
POC_Eval__VarD_VarL_VarR = ^TOC_Eval__VarD_VarL_VarR;
TOC_Eval__VarD_VarL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD, VOffsetL, VOffsetR: TVarStackOffset; end;
POC_Eval__VarD_VarL_PVarR = ^TOC_Eval__VarD_VarL_PVarR;
TOC_Eval__VarD_VarL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD, VOffsetL, VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__VarD_PVarL_PtrR = ^TOC_Eval__VarD_PVarL_PtrR;
TOC_Eval__VarD_PVarL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; PtrR: Pointer; end;
POC_Eval__VarD_PVarL_VarR = ^TOC_Eval__VarD_PVarL_VarR;
TOC_Eval__VarD_PVarL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; end;
POC_Eval__VarD_PVarL_PVarR = ^TOC_Eval__VarD_PVarL_PVarR;
TOC_Eval__VarD_PVarL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PVarD_PtrL_PtrR = ^TOC_Eval__PVarD_PtrL_PtrR;
TOC_Eval__PVarD_PtrL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; PtrL, PtrR: Pointer; end;
POC_Eval__PVarD_PtrL_VarR = ^TOC_Eval__PVarD_PtrL_VarR;
TOC_Eval__PVarD_PtrL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; end;
POC_Eval__PVarD_PtrL_PVarR = ^TOC_Eval__PVarD_PtrL_PVarR;
TOC_Eval__PVarD_PtrL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PVarD_VarL_PtrR = ^TOC_Eval__PVarD_VarL_PtrR;
TOC_Eval__PVarD_VarL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PtrR: Pointer; end;
POC_Eval__PVarD_VarL_VarR = ^TOC_Eval__PVarD_VarL_VarR;
TOC_Eval__PVarD_VarL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL, VOffsetR: TVarStackOffset; end;
POC_Eval__PVarD_VarL_PVarR = ^TOC_Eval__PVarD_VarL_PVarR;
TOC_Eval__PVarD_VarL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL, VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PVarD_PVarL_PtrR = ^TOC_Eval__PVarD_PVarL_PtrR;
TOC_Eval__PVarD_PVarL_PtrR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; PtrR: Pointer; end;
POC_Eval__PVarD_PVarL_VarR = ^TOC_Eval__PVarD_PVarL_VarR;
TOC_Eval__PVarD_PVarL_VarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; end;
POC_Eval__PVarD_PVarL_PVarR = ^TOC_Eval__PVarD_PVarL_PVarR;
TOC_Eval__PVarD_PVarL_PVarR = packed record Op: opCode; Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;

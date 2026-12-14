{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

  These are the evaluation related records for the bytecode.
}
{%MainUnit lpinterpreter.pas}

POC_Eval__PtrD_PtrL_PtrR = ^TOC_Eval__PtrD_PtrL_PtrR;
TOC_Eval__PtrD_PtrL_PtrR = record Proc: TLapeEvalProc; PtrD, PtrL, PtrR: Pointer; end;
POC_Eval__PtrD_PtrL_VarR = ^TOC_Eval__PtrD_PtrL_VarR;
TOC_Eval__PtrD_PtrL_VarR = record Proc: TLapeEvalProc; PtrD, PtrL: Pointer; VOffsetR: TVarStackOffset; end;
POC_Eval__PtrD_PtrL_PVarR = ^TOC_Eval__PtrD_PtrL_PVarR;
TOC_Eval__PtrD_PtrL_PVarR = record Proc: TLapeEvalProc; PtrD, PtrL: Pointer; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PtrD_VarL_PtrR = ^TOC_Eval__PtrD_VarL_PtrR;
TOC_Eval__PtrD_VarL_PtrR = record Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PtrR: Pointer; end;
POC_Eval__PtrD_VarL_VarR = ^TOC_Eval__PtrD_VarL_VarR;
TOC_Eval__PtrD_VarL_VarR = record Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL, VOffsetR: TVarStackOffset; end;
POC_Eval__PtrD_VarL_PVarR = ^TOC_Eval__PtrD_VarL_PVarR;
TOC_Eval__PtrD_VarL_PVarR = record Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL, VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PtrD_PVarL_PtrR = ^TOC_Eval__PtrD_PVarL_PtrR;
TOC_Eval__PtrD_PVarL_PtrR = record Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; PtrR: Pointer; end;
POC_Eval__PtrD_PVarL_VarR = ^TOC_Eval__PtrD_PVarL_VarR;
TOC_Eval__PtrD_PVarL_VarR = record Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; end;
POC_Eval__PtrD_PVarL_PVarR = ^TOC_Eval__PtrD_PVarL_PVarR;
TOC_Eval__PtrD_PVarL_PVarR = record Proc: TLapeEvalProc; PtrD: Pointer; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__VarD_PtrL_PtrR = ^TOC_Eval__VarD_PtrL_PtrR;
TOC_Eval__VarD_PtrL_PtrR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PtrL, PtrR: Pointer; end;
POC_Eval__VarD_PtrL_VarR = ^TOC_Eval__VarD_PtrL_VarR;
TOC_Eval__VarD_PtrL_VarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; end;
POC_Eval__VarD_PtrL_PVarR = ^TOC_Eval__VarD_PtrL_PVarR;
TOC_Eval__VarD_PtrL_PVarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__VarD_VarL_PtrR = ^TOC_Eval__VarD_VarL_PtrR;
TOC_Eval__VarD_VarL_PtrR = record Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PtrR: Pointer; end;
POC_Eval__VarD_VarL_VarR = ^TOC_Eval__VarD_VarL_VarR;
TOC_Eval__VarD_VarL_VarR = record Proc: TLapeEvalProc; VOffsetD, VOffsetL, VOffsetR: TVarStackOffset; end;
POC_Eval__VarD_VarL_PVarR = ^TOC_Eval__VarD_VarL_PVarR;
TOC_Eval__VarD_VarL_PVarR = record Proc: TLapeEvalProc; VOffsetD, VOffsetL, VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__VarD_PVarL_PtrR = ^TOC_Eval__VarD_PVarL_PtrR;
TOC_Eval__VarD_PVarL_PtrR = record Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; PtrR: Pointer; end;
POC_Eval__VarD_PVarL_VarR = ^TOC_Eval__VarD_PVarL_VarR;
TOC_Eval__VarD_PVarL_VarR = record Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; end;
POC_Eval__VarD_PVarL_PVarR = ^TOC_Eval__VarD_PVarL_PVarR;
TOC_Eval__VarD_PVarL_PVarR = record Proc: TLapeEvalProc; VOffsetD, VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PVarD_PtrL_PtrR = ^TOC_Eval__PVarD_PtrL_PtrR;
TOC_Eval__PVarD_PtrL_PtrR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; PtrL, PtrR: Pointer; end;
POC_Eval__PVarD_PtrL_VarR = ^TOC_Eval__PVarD_PtrL_VarR;
TOC_Eval__PVarD_PtrL_VarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; end;
POC_Eval__PVarD_PtrL_PVarR = ^TOC_Eval__PVarD_PtrL_PVarR;
TOC_Eval__PVarD_PtrL_PVarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; PtrL: Pointer; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PVarD_VarL_PtrR = ^TOC_Eval__PVarD_VarL_PtrR;
TOC_Eval__PVarD_VarL_PtrR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PtrR: Pointer; end;
POC_Eval__PVarD_VarL_VarR = ^TOC_Eval__PVarD_VarL_VarR;
TOC_Eval__PVarD_VarL_VarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL, VOffsetR: TVarStackOffset; end;
POC_Eval__PVarD_VarL_PVarR = ^TOC_Eval__PVarD_VarL_PVarR;
TOC_Eval__PVarD_VarL_PVarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL, VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;
POC_Eval__PVarD_PVarL_PtrR = ^TOC_Eval__PVarD_PVarL_PtrR;
TOC_Eval__PVarD_PVarL_PtrR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; PtrR: Pointer; end;
POC_Eval__PVarD_PVarL_VarR = ^TOC_Eval__PVarD_PVarL_VarR;
TOC_Eval__PVarD_PVarL_VarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; end;
POC_Eval__PVarD_PVarL_PVarR = ^TOC_Eval__PVarD_PVarL_PVarR;
TOC_Eval__PVarD_PVarL_PVarR = record Proc: TLapeEvalProc; VOffsetD: TVarStackOffset; PDestOffset: TPointerOffset; VOffsetL: TVarStackOffset; PLeftOffset: TPointerOffset; VOffsetR: TVarStackOffset; PRightOffset: TPointerOffset; end;

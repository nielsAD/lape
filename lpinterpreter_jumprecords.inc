{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  These are the jump related records for the bytecode.
}
{%MainUnit lpinterpreter.pas}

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

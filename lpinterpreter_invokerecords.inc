{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  These are the invoke related records for the bytecode.
}
{%MainUnit lpinterpreter.pas}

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

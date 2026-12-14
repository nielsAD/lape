{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

  These are the invoke related records for the bytecode.
}
{%MainUnit lpinterpreter.pas}

POC_Invoke_Var = ^TOC_Invoke_Var;
TOC_Invoke_Var = record
  VOffset: TVarStackOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_PVar = ^TOC_Invoke_PVar;
TOC_Invoke_PVar = record
  VOffset: TVarStackOffset;
  POffset: TPointerOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_Ptr = ^TOC_Invoke_Ptr;
TOC_Invoke_Ptr = record
  Ptr: Pointer;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_Var_Var = ^TOC_Invoke_Var_Var;
TOC_Invoke_Var_Var = record
  VOffsetS: TVarStackOffset;
  VOffsetD: TVarStackOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_Var_PVar = ^TOC_Invoke_Var_PVar;
TOC_Invoke_Var_PVar = record
  VOffsetS: TVarStackOffset;
  VOffsetD: TVarStackOffset;
  POffsetD: TPointerOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_Var_Ptr = ^TOC_Invoke_Var_Ptr;
TOC_Invoke_Var_Ptr = record
  VOffsetS: TVarStackOffset;
  PtrD: Pointer;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_PVar_Var = ^TOC_Invoke_PVar_Var;
TOC_Invoke_PVar_Var = record
  VOffsetS: TVarStackOffset;
  POffsetS: TPointerOffset;
  VOffsetD: TVarStackOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_PVar_PVar = ^TOC_Invoke_PVar_PVar;
TOC_Invoke_PVar_PVar = record
  VOffsetS: TVarStackOffset;
  POffsetS: TPointerOffset;
  VOffsetD: TVarStackOffset;
  POffsetD: TPointerOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_PVar_Ptr = ^TOC_Invoke_PVar_Ptr;
TOC_Invoke_PVar_Ptr = record
  VOffsetS: TVarStackOffset;
  POffsetS: TPointerOffset;
  PtrD: Pointer;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_Ptr_Var = ^TOC_Invoke_Ptr_Var;
TOC_Invoke_Ptr_Var = record
  PtrS: Pointer;
  VOffsetD: TVarStackOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_Ptr_PVar = ^TOC_Invoke_Ptr_PVar;
TOC_Invoke_Ptr_PVar = record
  PtrS: Pointer;
  VOffsetD: TVarStackOffset;
  POffsetD: TPointerOffset;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

POC_Invoke_Ptr_Ptr = ^TOC_Invoke_Ptr_Ptr;
TOC_Invoke_Ptr_Ptr = record
  PtrS: Pointer;
  PtrD: Pointer;
  ParamSize: TParamSize;
  AOffset: TVarStackOffset;
end;

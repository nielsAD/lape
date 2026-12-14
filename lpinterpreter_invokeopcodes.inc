{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

  These are the invoke related opcodes for the bytecode.
}
{%MainUnit lpinterpreter.pas}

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

{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

  These are the jump related opcodes for the bytecode.
}
{%MainUnit lpinterpreter.pas}

ocJmp,                                                     //Jmp TCodePos
ocJmpR,                                                    //JmpR TCodeOffset

//jump relative if
ocJmpRIf8_Var,                                              //JmpRIf8_Var TCodeOffset TVarStackOffset
ocJmpRIf16_Var,                                             //JmpRIf16_Var TCodeOffset TVarStackOffset
ocJmpRIf32_Var,                                             //JmpRIf32_Var TCodeOffset TVarStackOffset
ocJmpRIf64_Var,                                             //JmpRIf64_Var TCodeOffset TVarStackOffset
ocJmpRIf8_Ptr,                                              //JmpRIf8_Ptr TCodeOffset Pointer
ocJmpRIf16_Ptr,                                             //JmpRIf16_Ptr TCodeOffset Pointer
ocJmpRIf32_Ptr,                                             //JmpRIf32_Ptr TCodeOffset Pointer
ocJmpRIf64_Ptr,                                             //JmpRIf64_Ptr TCodeOffset Pointer
ocJmpRIf8_PVar,                                             //JmpRIf8_PVar TCodeOffset TVarStackOffset TPointerOffset
ocJmpRIf16_PVar,                                            //JmpRIf16_PVar TCodeOffset TVarStackOffset TPointerOffset
ocJmpRIf32_PVar,                                            //JmpRIf32_PVar TCodeOffset TVarStackOffset TPointerOffset
ocJmpRIf64_PVar,                                            //JmpRIf64_PVar TCodeOffset TVarStackOffset TPointerOffset

//jump relative if not
ocJmpRIfNot8_Var,                                           //JmpRIfNot8_Var TCodeOffset TVarStackOffset
ocJmpRIfNot16_Var,                                          //JmpRIfNot16_Var TCodeOffset TVarStackOffset
ocJmpRIfNot32_Var,                                          //JmpRIfNot32_Var TCodeOffset TVarStackOffset
ocJmpRIfNot64_Var,                                          //JmpRIfNot64_Var TCodeOffset TVarStackOffset
ocJmpRIfNot8_Ptr,                                           //JmpRIfNot8_Ptr TCodeOffset Pointer
ocJmpRIfNot16_Ptr,                                          //JmpRIfNot16_Ptr TCodeOffset Pointer
ocJmpRIfNot32_Ptr,                                          //JmpRIfNot32_Ptr TCodeOffset Pointer
ocJmpRIfNot64_Ptr,                                          //JmpRIfNot64_Ptr TCodeOffset Pointer
ocJmpRIfNot8_PVar,                                          //JmpRIfNot8_PVar TCodeOffset TVarStackOffset TPointerOffset
ocJmpRIfNot16_PVar,                                         //JmpRIfNot16_PVar TCodeOffset TVarStackOffset TPointerOffset
ocJmpRIfNot32_PVar,                                         //JmpRIfNot32_PVar TCodeOffset TVarStackOffset TPointerOffset
ocJmpRIfNot64_PVar,                                         //JmpRIfNot64_PVar TCodeOffset TVarStackOffset TPointerOffset


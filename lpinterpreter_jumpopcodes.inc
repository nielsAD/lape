{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  These are the jump related opcodes for the bytecode.
}
{%MainUnit lpinterpreter.pas}

ocJmpR,                                                    //JmpR TCodeOffset

//jump relative if
ocJmpRIf_Var,                                              //JmpRIf_Var TCodeOffset TVarStackOffset
ocJmpRIf_Ptr,                                              //JmpRIf_Ptr TCodeOffset Pointer
ocJmpRIf_PVar,                                             //JmpRIf_PVar TCodeOffset TVarStackOffset TPointerOffset

//jump relative if not
ocJmpRIfNot_Var,                                           //JmpRIfNot_Var TCodeOffset TVarStackOffset
ocJmpRIfNot_Ptr,                                           //JmpRIfNot_Ptr TCodeOffset Pointer
ocJmpRIfNot_PVar,                                          //JmpRIfNot_PVar TCodeOffset TVarStackOffset TPointerOffset


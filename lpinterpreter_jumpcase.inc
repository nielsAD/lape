{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  This include directs the jump opcodes to the related functions.
}
{%MainUnit lpinterpreter.pas}

ocJmpR: DoJmpR();

//jump relative if
ocJmpRIf_Var: DoJmpRIf_Var();
ocJmpRIf_Ptr: DoJmpRIf_Ptr();
ocJmpRIf_PVar: DoJmpRIf_PVar();

//jump relative if not
ocJmpRIfNot_Var: DoJmpRIfNot_Var();
ocJmpRIfNot_Ptr: DoJmpRIfNot_Ptr();
ocJmpRIfNot_PVar: DoJmpRIfNot_PVar();

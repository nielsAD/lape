{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: GNU Lesser GPL (http://www.gnu.org/licenses/lgpl.html)

  This include directs the jump opcodes to the related functions.
}
{%MainUnit lpinterpreter.pas}

ocJmp: DoJmp();
ocJmpR: DoJmpR();

//jump relative if
ocJmpRIf8_Var: DoJmpRIf8_Var();
ocJmpRIf16_Var: DoJmpRIf16_Var();
ocJmpRIf32_Var: DoJmpRIf32_Var();
ocJmpRIf64_Var: DoJmpRIf64_Var();
ocJmpRIf8_Ptr: DoJmpRIf8_Ptr();
ocJmpRIf16_Ptr: DoJmpRIf16_Ptr();
ocJmpRIf32_Ptr: DoJmpRIf32_Ptr();
ocJmpRIf64_Ptr: DoJmpRIf64_Ptr();
ocJmpRIf8_PVar: DoJmpRIf8_PVar();
ocJmpRIf16_PVar: DoJmpRIf16_PVar();
ocJmpRIf32_PVar: DoJmpRIf32_PVar();
ocJmpRIf64_PVar: DoJmpRIf64_PVar();

//jump relative if not
ocJmpRIfNot8_Var: DoJmpRIfNot8_Var();
ocJmpRIfNot16_Var: DoJmpRIfNot16_Var();
ocJmpRIfNot32_Var: DoJmpRIfNot32_Var();
ocJmpRIfNot64_Var: DoJmpRIfNot64_Var();
ocJmpRIfNot8_Ptr: DoJmpRIfNot8_Ptr();
ocJmpRIfNot16_Ptr: DoJmpRIfNot16_Ptr();
ocJmpRIfNot32_Ptr: DoJmpRIfNot32_Ptr();
ocJmpRIfNot64_Ptr: DoJmpRIfNot64_Ptr();
ocJmpRIfNot8_PVar: DoJmpRIfNot8_PVar();
ocJmpRIfNot16_PVar: DoJmpRIfNot16_PVar();
ocJmpRIfNot32_PVar: DoJmpRIfNot32_PVar();
ocJmpRIfNot64_PVar: DoJmpRIfNot64_PVar();

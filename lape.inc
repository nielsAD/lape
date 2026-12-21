{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Defines for the Lape project.
}

{.$DEFINE Lape_CDECL}                    //CDECL function headers for callbacks/evaluations (useful for plugins/ffi)
{$DEFINE Lape_Inline}                   //Compile with function inlining where it could be benefitial (faster, harder debugging)
{$DEFINE Lape_PascalLabels}             //Label sections and declarations with colon, instead of label type and label() method
{.$DEFINE Lape_Unicode}                  //Use unicodestrings
{.$DEFINE Lape_NoExtended}               //No extended type
{.$DEFINE Lape_Checkpoint}               //TLapeCodeRunner.OnCheckpoint is called after each jump and call


{$IFDEF FPC}
  {$MODE objfpc}{$H+}
  {$MODESWITCH advancedrecords}
{$ELSE}
  {$DEFINE Delphi}
  {$DEFINE Lape_Unicode} // Delphi: The default string type is UnicodeString.
  {$POINTERMATH ON}

  {$IFDEF WIN64}
    {$DEFINE CPUX86_64}
  {$ELSE}
    {$DEFINE CPU86}
  {$ENDIF}
{$ENDIF}

{$MINENUMSIZE 4}
{$BOOLEVAL OFF} // Lape relies on short-circuit evaluation, like the tokenizer's lookahead past a #0.

// https://bugs.freepascal.org/view.php?id=37305
{$IF (DEFINED(FPC) and ((FPC_FULLVERSION=30200) or (FPC_FULLVERSION=30201)))}
  {$OPTIMIZATION NOLOOPUNROLL}
{$ENDIF}

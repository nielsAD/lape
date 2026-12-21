{
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0)

  Example of the full pipeline: compile a script, then call a script method from the host with TLapeInvokeHelper.
}
program example;

{$I lape.inc}

uses
  SysUtils,
  lpcompiler, lpinvokehelper;

const
  Script =
    'type'                                                       + LineEnding +
    '  TIntArray = array of Int32;'                              + LineEnding +
    ''                                                           + LineEnding +
    'function QuickSort(Arr: TIntArray): TIntArray;'             + LineEnding +
    ''                                                           + LineEnding +
    '  procedure Sort(var Arr: TIntArray; Lo, Hi: Int32);'       + LineEnding +
    '  var'                                                      + LineEnding +
    '    i, j, Pivot: Int32;'                                    + LineEnding +
    '  begin'                                                    + LineEnding +
    '    i := Lo;'                                               + LineEnding +
    '    j := Hi;'                                               + LineEnding +
    '    Pivot := Arr[(Lo + Hi) div 2];'                         + LineEnding +
    '    while (i <= j) do'                                      + LineEnding +
    '    begin'                                                  + LineEnding +
    '      while (Arr[i] < Pivot) do Inc(i);'                    + LineEnding +
    '      while (Arr[j] > Pivot) do Dec(j);'                    + LineEnding +
    '      if (i <= j) then'                                     + LineEnding +
    '      begin'                                                + LineEnding +
    '        Swap(Arr[i], Arr[j]);'                              + LineEnding +
    '        Inc(i);'                                            + LineEnding +
    '        Dec(j);'                                            + LineEnding +
    '      end;'                                                 + LineEnding +
    '    end;'                                                   + LineEnding +
    '    if (Lo < j) then Sort(Arr, Lo, j);'                     + LineEnding +
    '    if (i < Hi) then Sort(Arr, i, Hi);'                     + LineEnding +
    '  end;'                                                     + LineEnding +
    ''                                                           + LineEnding +
    'begin'                                                      + LineEnding +
    '  Result := Copy(Arr);'                                     + LineEnding +
    '  if (Length(Result) > 1) then'                             + LineEnding +
    '    Sort(Result, 0, High(Result));'                         + LineEnding +
    'end;'                                                       + LineEnding +
    ''                                                           + LineEnding +
    'begin'                                                      + LineEnding +
    'end.';

type
  TIntArray = array of Int32;

var
  Compiler: TLapeCompiler;
  Helper: TLapeInvokeHelper;
  Values, Sorted: TIntArray;
  i: Integer;
begin
  Compiler := TLapeCompiler.Create(Script);
  try
    if (not Compiler.Compile()) then
      raise Exception.Create('Compiling failed');

    Values := [5, 3, 9, 1, 7, 2, 8];

    Helper := TLapeInvokeHelper.Create(Compiler);
    try
      Helper.setMethod('QuickSort');
      Helper.addParam(@Values);
      Sorted := TIntArray(Helper.Call()^);
    finally
      Helper.Free();
    end;

    for i := 0 to High(Sorted) do
      Write(Sorted[i], ' ');
    WriteLn();
  finally
    Compiler.Free();
  end;
end.

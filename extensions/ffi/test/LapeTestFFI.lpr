program LapeTestFFI;

{$i lape.inc}

uses
  SysUtils, ffi, ffitestbase,
  ffitest_default, ffitest_cdecl, ffitest_stdcall, ffitest_pascal, ffitest_register;

var
  Failed: Integer;
begin
  {$IF DEFINED(MSWINDOWS) AND DECLARED(LoadFFI)}
  if (not FFILoaded()) then
    LoadFFI(
    {$IFDEF Win32}
    '..\bin\win32'
    {$ELSE}
    '..\bin\win64'
    {$ENDIF}
    );
  {$IFEND}

  if (not FFILoaded()) then
  begin
    WriteLn('Cannot find libffi.');
    ExitCode := 221;
    Exit;
  end;

  // Calling conventions the platform doesn't have, or that are its default, are skipped.
  Failed := ffitest_default.RunTests() +
            ffitest_cdecl.RunTests() +
            ffitest_stdcall.RunTests() +
            ffitest_pascal.RunTests() +
            ffitest_register.RunTests();

  WriteLn(Format('%d tests failed in total', [Failed]));
  ExitCode := Failed;
end.

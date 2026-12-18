unit ffitestbase;

{$i lape.inc}

interface

uses
  SysUtils,
  lptypes, lpvartypes, lpcompiler, lptree, lpparser, lpinterpreter, lpmessages,
  lpffiwrappers, ffi, lpffi;

type
  TRunFun = function(p: Pointer): Boolean;

  TStrArr = array of lpString;
  TIntArr = array of Int16;
  TStatPackArr = array[0..2] of Int8;

  TShortRec   =        record a: Int8; end;
  TPackRec    = packed record b: Int16; x: Int8; end;
  TStrRec     =        record c: lpString; end;
  TStrRec2    =        record a, b: lpString; end;
  TStrRec3    =        record a: lpString; b: Int64; c: lpString; end;
  TLargeRec   =        record a: UInt8; b,c: UInt64; d: UInt8; end;
  TRecTest2   =        record a: Int16; end;
  TRecTest4   =        record a: Int32; end;
  TRecTest8   =        record a, b: Int32; end;
  TRecTest16  =        record a, b, c, d: Int32; end;
  TRecTest32  =        record a, b, c, d: Int64; end;
  TRecTest64  =        record a, b, c, d, e, f, g, h: Int64; end;
  TRecDD      =        record a, b: Double; end;
  TRecSS      =        record a, b: Single; end;
  TRecSSS     =        record a, b, c: Single; end;
  TRecIS      =        record a: Int32; b: Single; end;
  TRecBD      =        record a: Int8; b: Double; end;
  TRecID      =        record a: Int64; b: Double; end;
  TRecDDD     =        record a, b, c: Double; end;
  TNestRec    =        record a: TStrRec; b: Int32; c: TStrRec2; end;

  // Same layout as TTestObject in ffitests.inc.
  TTestData = record
    MagicToken: NativeInt;
    Success: Boolean;
  end;

  TRunProc = record
    Fun: Pointer;
    Run: Pointer; // A TRunFun
    Str: lpString;
    Arg: lpString;
  end;

const
  TestMagicToken = 12345;

function TestBiDiFFI(Header: lpString; ImportFun: Pointer; RunFun: TRunFun; RunStr: lpString = ''; ImportABI: TFFIABI = FFI_DEFAULT_ABI; ExportABI: TFFIABI = FFI_DEFAULT_ABI): Boolean;

implementation

function TestBiDiFFI(Header: lpString; ImportFun: Pointer; RunFun: TRunFun; RunStr: lpString = ''; ImportABI: TFFIABI = FFI_DEFAULT_ABI; ExportABI: TFFIABI = FFI_DEFAULT_ABI): Boolean;
var
  i: TImportClosure;
  e: TExportClosure;
  v: TLapeGlobalVar;
  s: lpString;
  p: Integer;
  m: TLapeTree_Method;
  t: TTestData;
begin
  i := nil;
  e := nil;
  s := '';
  t.MagicToken := TestMagicToken;
  t.Success := False;
  Result := False;

  try
    with TLapeCompiler.Create(TLapeTokenizerString.Create('begin ' + RunStr + ' end.')) do
    try
      InitializeFFI(GetSelf() as TLapeCompiler);

      Options := Options + [lcoAssertions, lcoLooseSyntax];

      addGlobalVar(
        addGlobalType('record MagicToken: NativeInt; Success: Boolean; end', 'TTest'),
        @t,
        'Test'
      );

      addGlobalType({$IFDEF Lape_NoExtended}'Double'{$ELSE}'Extended'{$ENDIF}, 'lpFloat');

      addDelayedCode('function LapeCallback: Int32; begin Result := 1989; end;');
      addDelayedCode('function LapeCallback2: Int32; begin Result := 2024; end;');
      addDelayedCode('function TTest.LapeCallback: Int32; begin Assert(Self.MagicToken = 12345); Result := 1989; end;');

      addGlobalVar('TFFI_ABI', 'TFFI_ABI('+IntToStr(Ord(ExportABI))+')', 'TEST_ABI').isConstant := True;
      addGlobalType('native(type function(const a: NativeInt): NativeInt, TEST_ABI)', 'TNativeFunc1');
      addGlobalType('native(type function: Int32 of object, TEST_ABI)', 'TNativeMethod1');

      addGlobalType('(ESmallFirst = ' + IntToStr(Ord(Low(ELapeSmallEnum))) + ', ESmallLast = ' + IntToStr(Ord(High(ELapeSmallEnum))) + ')', 'TSmallEnum');
      addGlobalType('(ELargeFirst = ' + IntToStr(Ord(Low(ELapeSmallEnum))) + ', ELargeLast = ' + IntToStr(Ord(High(ELapeLargeEnum))) + ')', 'TLargeEnum');
      addGlobalType('set of TSmallEnum', 'TSmallSet');

      addGlobalType('array of Int16',  'TIntArr');
      addGlobalType('array of string', 'TStrArr');

      addGlobalType('       record a: Int8;           end', 'TShortRec');
      addGlobalType('packed record b: Int16; x: Int8; end', 'TPackRec');
      addGlobalType('       record c: string;         end', 'TStrRec');
      addGlobalType('       record a, b: string;      end', 'TStrRec2');
      addGlobalType('       record a: string; b: Int64; c: string; end', 'TStrRec3');
      addGlobalType('       record a: UInt8; b,c: UInt64; d: UInt8; end', 'TLargeRec');
      addGlobalType('       record a: Int16; end;', 'TRecTest2');
      addGlobalType('       record a: Int32; end;', 'TRecTest4');
      addGlobalType('       record a, b: Int32; end;', 'TRecTest8');
      addGlobalType('       record a, b, c, d: Int32; end;', 'TRecTest16');
      addGlobalType('       record a, b, c, d: Int64; end;', 'TRecTest32');
      addGlobalType('       record a, b, c, d, e, f, g, h: Int64; end;', 'TRecTest64');
      addGlobalType('       record a, b: Double; end;', 'TRecDD');
      addGlobalType('       record a, b: Single; end;', 'TRecSS');
      addGlobalType('       record a, b, c: Single; end;', 'TRecSSS');
      addGlobalType('       record a: Int32; b: Single; end;', 'TRecIS');
      addGlobalType('       record a: Int8; b: Double; end;', 'TRecBD');
      addGlobalType('       record a: Int64; b: Double; end;', 'TRecID');
      addGlobalType('       record a, b, c: Double; end;', 'TRecDDD');
      addGlobalType('       record a: TStrRec; b: Int32; c: TStrRec2; end;', 'TNestRec');

      i := LapeImportWrapper(ImportFun, TLapeCompiler(GetSelf()), Header, ImportABI);
      v := addGlobalFunc(Header, i.Func);
      Assert(v.VarType is TLapeType_Method);

      for p := 0 to TLapeType_Method(v.VarType).Params.Count - 1 do
      begin
        if (s <> '') then
          s := s + ',';
        s := s + 'Param' + IntToStr(p);
      end;

      if (TLapeType_Method(v.VarType).Res <> nil) then
        s := 'begin Result := ' + v.Name + '(' + s + '); end;'
      else
        s := 'begin '           + v.Name + '(' + s + '); end;';

      m := addGlobalFunc(v.VarType as TLapeType_Method, 'TestMe', s);

      if (m = nil) or (m.Method = nil) or (not Compile()) then
        LapeException('Could not compile ' + Header);

      e := LapeExportWrapper(m.Method, ExportABI);

      Write(Format('Testing  %-6s :: %8s <-> %-8s :: ', [v.Name, ABIToStr(ImportABI), ABIToStr(ExportABI)]));

      with TLapeCodeRunner.Create(Emitter) do
      try
        Run();
      finally
        Free();
      end;

      Result := RunFun(e.Func);

      if Result then
        WriteLn('Passed')
      else
        WriteLn('Failed');
    finally
      Free();
      if (i <> nil) then
        i.Free();
      if (e <> nil) then
        e.Free();
    end;
  except
    on E: Exception do
    begin
      WriteLn('Failed :: ', e.Message);
      Result := False;
    end
  end;
end;

end.

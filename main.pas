unit Main;

{$I lape.inc}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Menus,
  StdCtrls, ExtCtrls, AsyncProcess, SynEdit, SynEditTypes, SynEditMiscClasses, SynEditMouseCmds, SynHighlighterPas, IniPropStorage,
  lptypes, lpvartypes, lpcompiler;

type
  TMainForm = class(TForm)
    SplitterBottom: TSplitter;
    SplitterMiddle: TSplitter;
    PasSyn: TSynFreePascalSyn;

    procedure FormCreate(Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
  private
    FEditorScript: TSynEdit;
    FEditorDecompiled: TSynEdit;
    FEditorOutput: TSynEdit;
    FStorage: TIniPropStorage;
    FScriptMenu: TPopupMenu;
    FCompileErrorLine: Integer;
    FButtons: TPanel;
    FBtnRun, FBtnBench: TButton;
    FProcess: TAsyncProcess;
    FBuilding: Boolean;   // FProcess running lazbuild
    FBuildOutput: string; // lazbuild LapeTest.lpi
    FBench: Boolean;      // run benchmark rather than tests

    function CreateCompiler: TLapeCompiler;
    procedure AddDecompiled(Compiler: TLapeCompiler);
    procedure ScriptLineMarkup(Sender: TObject; Line: Integer; var Special: Boolean; Markup: TSynSelectedColor);
    procedure SplitterPaint(Sender: TObject);
    procedure StorageRestored(Sender: TObject);
    procedure ScriptMenuPopup(Sender: TObject);
    procedure OpenScript(const FileName: string);
    procedure MenuOpen(Sender: TObject);
    procedure MenuOpenRecent(Sender: TObject);
    procedure MenuResetDefault(Sender: TObject);
    procedure WriteHint(Sender: TLapeCompilerBase; Msg: lpString);
    procedure AppendOutput(s: string);
    procedure AddLine(s: string);
    procedure BtnRunClick(Sender: TObject);
    procedure BtnBuildClick(Sender: TObject);
    procedure ProcessReadData(Sender: TObject);
    procedure ProcessTerminate(Sender: TObject);
  end;

var
  MainForm: TMainForm;

implementation

uses
  {$IFDEF WINDOWS}
  Windows,
  {$ENDIF}
  Dialogs, Process, LCLType, SynEditHighlighter, SynEditMarkupWordGroup,
  lpmessages, lputils, lpinterpreter, lpdisassembler, lpffi, ffi;

{$R *.lfm}

const
  ScriptName = 'main';

  DefaultScript =
    'type'                                         + LineEnding +
    '  TPoint = record'                            + LineEnding +
    '    x, y: Int32;'                             + LineEnding +
    '  end;'                                       + LineEnding +
    '  TPointArray = array of TPoint;'             + LineEnding +
    ''                                             + LineEnding +
    'function TPoint.Sum(): Int32;'                + LineEnding +
    'begin'                                        + LineEnding +
    '  Result := Self.X + Self.Y;'                 + LineEnding +
    'end;'                                         + LineEnding +
    ''                                             + LineEnding +
    'var'                                          + LineEnding +
    '  tpa: TPointArray := [[1,2], [3,4]];'        + LineEnding +
    '  i: Int32;'                                  + LineEnding +
    'begin'                                        + LineEnding +
    '  for i := 0 to High(tpa) do'                 + LineEnding +
    '    if (i mod 2 = 1) then'                    + LineEnding +
    '      WriteLn(''odd '', tpa[i].Sum())'        + LineEnding +
    '    else'                                     + LineEnding +
    '      WriteLn(''even '', tpa[i].Sum());'      + LineEnding +
    'end.'                                         + LineEnding;

function CreateEditor(AOwner: TComponent): TSynEdit;
var
  i: Integer;
begin
  Result := TSynEdit.Create(AOwner);
  Result.BorderStyle := bsNone;
  Result.Font.Size := 10;
  Result.Font.Quality := fqCleartypeNatural;
  Result.Font.Color := TColor($1F1F1F);
  Result.Color := TColor($CFCAC8);
  Result.SelectedColor.Background := TColor($D4B9A6);
  Result.SelectedColor.Foreground := clNone;
  Result.HighlightAllColor.Background := TColor($BDB5B1);
  Result.HighlightAllColor.Foreground := clNone;
  Result.HighlightAllColor.FrameColor := clNone;
  Result.Gutter.Color := TColor($CFCAC8);
  for i := 0 to Result.Gutter.Parts.Count - 1 do
    Result.Gutter.Parts[i].MarkupInfo.Background := TColor($CFCAC8);
  Result.Gutter.LineNumberPart().MarkupInfo.Foreground := TColor($78726E);
  Result.Gutter.SeparatorPart().MarkupInfo.Foreground := TColor($CFCAC8);
  Result.Options := Result.Options + [eoHideRightMargin] - [eoSmartTabs];
  Result.MouseOptions := Result.MouseOptions - [emCtrlWheelZoom];

  if (Screen.Fonts.IndexOf('Cascadia Code Semilight') > -1) then
    Result.Font.Name := 'Cascadia Code Semilight';
end;

function HighResolutionTime: Double;
{$IFDEF WINDOWS}
var
  Frequency: Int64 = 0;
  Count: Int64 = 0;
begin
  QueryPerformanceFrequency(Frequency);
  QueryPerformanceCounter(Count);

  Result := Count / Frequency * 1000;
end;
{$ELSE}
begin
  Result := GetTickCount64();
end;
{$ENDIF}

function AppFolder: string;
begin
  Result := GetUserDir() + '.lape' + PathDelim;
end;

function TestsFolder: string;
begin
  Result := ExtractFilePath(Application.ExeName) + 'tests' + PathDelim;
end;

function LoadRecent: TStringList;
begin
  Result := TStringList.Create();
  if FileExists(AppFolder() + 'recent.txt') then
    Result.LoadFromFile(AppFolder() + 'recent.txt');
end;

procedure _LapeWrite(const Params: PParamArray); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  TMainForm(Params^[0]).AppendOutput({$IF DEFINED(Lape_Unicode)}UTF8Encode(PlpString(Params^[1])^){$ELSE}PlpString(Params^[1])^{$IFEND});
end;

procedure _LapeWriteLn(const Params: PParamArray); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  TMainForm(Params^[0]).AppendOutput(LineEnding);
end;

procedure TMainForm.FormCreate(Sender: TObject);

  procedure Colors(Attri: TSynHighlighterAttributes; Color: TColor; Style: TFontStyles = []);
  begin
    Attri.Foreground := Color;
    Attri.Background := clNone;
    Attri.Style := Style;
  end;

  function AddButton(const ACaption: string; AAlign: TAlign; OnClick: TNotifyEvent): TButton;
  begin
    Result := TButton.Create(Self);
    Result.Parent := FButtons;
    Result.Caption := ACaption;
    Result.Align := AAlign;
    Result.AutoSize := True;
    Result.BorderSpacing.Around := 6;
    Result.OnClick := OnClick;
  end;

var
  i: Integer;
begin
  ForceDirectories(AppFolder());

  FButtons := TPanel.Create(Self);
  FButtons.Parent := Self;
  FButtons.Align := alTop;
  FButtons.AutoSize := True;
  FButtons.BevelOuter := bvNone;
  FBtnRun := AddButton('Run', alLeft, @BtnRunClick);
  FBtnBench := AddButton('Run Bench', alRight, @BtnBuildClick);
  AddButton('Run Tests', alRight, @BtnBuildClick);

  FProcess := TAsyncProcess.Create(Self);
  FProcess.Options := [poUsePipes];
  FProcess.ShowWindow := swoNone;
  FProcess.OnReadData := @ProcessReadData;
  FProcess.OnTerminate := @ProcessTerminate;

  FEditorOutput := CreateEditor(Self);
  FEditorOutput.Name := 'FEditorOutput';
  FEditorOutput.Parent := Self;
  FEditorOutput.Top := ClientHeight;
  FEditorOutput.Height := Scale96ToScreen(80);
  FEditorOutput.Align := alBottom;
  FEditorOutput.ReadOnly := True;
  FEditorOutput.Options := FEditorOutput.Options - [eoTrimTrailingSpaces];
  FEditorOutput.ScrollBars := ssAutoBoth;
  FEditorOutput.Font.Size := 9;
  FEditorOutput.Text := 'Welcome to Lape';
  for i := 0 to FEditorOutput.Gutter.Parts.Count - 1 do
    FEditorOutput.Gutter.Parts[i].Visible := False;
  FEditorOutput.Gutter.LeftOffset := 0;
  FEditorOutput.Gutter.RightOffset := Scale96ToScreen(3);
  SplitterBottom.Top := FEditorOutput.Top - SplitterBottom.Height;

  FEditorScript := CreateEditor(Self);
  FEditorScript.Name := 'FEditorScript';
  FEditorScript.Parent := Self;
  FEditorScript.Left := 0;
  FEditorScript.Width := ClientWidth div 2;
  FEditorScript.Align := alLeft;
  FEditorScript.Highlighter := PasSyn;
  FEditorScript.TabWidth := 2;

  if FileExists(AppFolder() + 'main.lap') then
    FEditorScript.Lines.LoadFromFile(AppFolder() + 'main.lap')
  else
    FEditorScript.Lines.Text := DefaultScript;

  FEditorScript.Gutter.ChangesPart().Free();
  FEditorScript.Gutter.CodeFoldPart().Free();
  FEditorScript.Gutter.MarksPart().Free();
  FEditorScript.Gutter.LeftOffset := FEditorScript.Scale96ToScreen(5);
  FEditorScript.Gutter.RightOffset := FEditorScript.Scale96ToScreen(5);
  FEditorScript.LineHighlightColor.Background := TColor($C8C1BE);
  FEditorScript.BracketMatchColor.Background := TColor($BDB5B1);
  FEditorScript.BracketMatchColor.Foreground := clNone;
  FEditorScript.BracketMatchColor.Style := [];
  with FEditorScript.MarkupByClass[TSynEditMarkupWordGroup].MarkupInfo do
  begin
    Background := TColor($BDB5B1);
    Foreground := clNone;
    FrameColor := clNone;
    Style := [];
  end;
  FScriptMenu := TPopupMenu.Create(Self);
  FScriptMenu.OnPopup := @ScriptMenuPopup;
  FEditorScript.PopupMenu := FScriptMenu;
  FEditorScript.OnSpecialLineMarkup := @ScriptLineMarkup;

  SplitterMiddle.Left := FEditorScript.Width + 1;
  SplitterMiddle.Align := alLeft;

  FEditorDecompiled := CreateEditor(Self);
  FEditorDecompiled.Parent := Self;
  FEditorDecompiled.Align := alClient;
  FEditorDecompiled.ReadOnly := True;
  FEditorDecompiled.Font.Size := 9;
  FEditorDecompiled.Gutter.Visible := False;
  FEditorDecompiled.LineHighlightColor.Background := TColor($C8C1BE);

  Width := Round(Screen.WorkAreaWidth * 0.7);
  Height := Round(Screen.WorkAreaHeight * 0.75);
  FEditorScript.Width := ClientWidth div 2;

  FStorage := TIniPropStorage.Create(Self);
  FStorage.IniFileName := AppFolder() + 'main.ini';
  SessionProperties := 'Left;Top;Width;Height;WindowState;FEditorOutput.Height;FEditorScript.Width';
  FStorage.OnRestoreProperties := @StorageRestored;
  if FileExists(FStorage.IniFileName) then
    Position := poDesigned;
  SplitterBottom.OnPaint := @SplitterPaint;
  SplitterMiddle.OnPaint := @SplitterPaint;

  Colors(PasSyn.KeyAttri, TColor($B33300));
  Colors(PasSyn.ModifierAttri, TColor($B33300));
  Colors(PasSyn.CommentAttri, TColor($5E5E5E), [fsItalic]);
  Colors(PasSyn.StringAttri, TColor($190FB4));
  Colors(PasSyn.NumberAttri, TColor($007D19));
  Colors(PasSyn.DirectiveAttri, TColor($0D889E));
  Colors(PasSyn.SymbolAttri, TColor($1F1F1F));
  Colors(PasSyn.IdentifierAttri, TColor($1F1F1F));
  Colors(PasSyn.AsmAttri, TColor($1F1F1F));
  PasSyn.CaseLabelAttri.Style := [];
  for i := 0 to PasSyn.DividerDrawConfigCount - 1 do
    PasSyn.DividerDrawConfig[i].MaxDrawDepth := 0;
end;

procedure TMainForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  FStorage.Save();
  FEditorScript.Lines.SaveToFile(AppFolder() + 'main.lap');
end;

procedure TMainForm.FormKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if (Key = VK_R) and (Shift = [ssAlt]) then
  begin
    Key := 0;
    FBtnRun.Click();
  end;
end;

function TMainForm.CreateCompiler: TLapeCompiler;
begin
  Result := TLapeCompiler.Create({$IF DEFINED(Lape_Unicode)}UTF8Decode(FEditorScript.Lines.Text){$ELSE}FEditorScript.Lines.Text{$IFEND}, ScriptName);
  try
    InitializeFFI(Result);
    InitializePascalScriptBasics(Result, [psiTypeAlias]);

    Result.addGlobalMethod('procedure _Write(s: string); override;', @_LapeWrite, Self);
    Result.addGlobalMethod('procedure _WriteLn; override;', @_LapeWriteLn, Self);
  except
    Result.Free();
    raise;
  end;
end;

procedure TMainForm.AddDecompiled(Compiler: TLapeCompiler);
var
  Lines: TStringList;
  TopLine, CaretY: Integer;
begin
  Lines := TStringList.Create();
  try
    DisassembleCode(Compiler, Lines);

    TopLine := FEditorDecompiled.TopLine;
    CaretY := FEditorDecompiled.CaretY;
    FEditorDecompiled.BeginUpdate();
    try
      FEditorDecompiled.Text := Lines.Text;
      FEditorDecompiled.CaretY := CaretY;
      FEditorDecompiled.TopLine := TopLine;
    finally
      FEditorDecompiled.EndUpdate();
    end;
  finally
    Lines.Free();
  end;
end;

procedure TMainForm.ScriptLineMarkup(Sender: TObject; Line: Integer; var Special: Boolean; Markup: TSynSelectedColor);
begin
  if (Line = FCompileErrorLine) then
  begin
    Special := True;
    Markup.Foreground := clNone;
    Markup.Background := TColor($A9A9D9);
  end;
end;

procedure TMainForm.SplitterPaint(Sender: TObject);
begin
  with TSplitter(Sender) do
  begin
    Canvas.Brush.Color := FEditorOutput.Color;
    Canvas.FillRect(ClientRect);
  end;
end;

procedure TMainForm.StorageRestored(Sender: TObject);
begin
  if (FEditorScript.Width > ClientWidth - Scale96ToScreen(100)) then
    FEditorScript.Width := ClientWidth div 2;
end;

procedure TMainForm.ScriptMenuPopup(Sender: TObject);

  procedure Add(const ACaption, AHint: string; OnClick: TNotifyEvent);
  var
    Item: TMenuItem;
  begin
    Item := TMenuItem.Create(FScriptMenu);
    Item.Caption := ACaption;
    Item.Hint := AHint;
    Item.OnClick := OnClick;
    FScriptMenu.Items.Add(Item);
  end;

var
  Recent: TStringList;
  i: Integer;
begin
  FScriptMenu.Items.Clear();
  Add('Open...', '', @MenuOpen);

  Recent := LoadRecent();
  try
    if (Recent.Count > 0) then
      Add('-', '', nil);
    for i := 0 to Recent.Count - 1 do
      if FileExists(Recent[i]) then
        Add(ExtractFileName(Recent[i]) + '  (' + ExtractFileDir(Recent[i]) + ')', Recent[i], @MenuOpenRecent);
  finally
    Recent.Free();
  end;

  Add('-', '', nil);
  Add('Reset to default', '', @MenuResetDefault);
end;

procedure TMainForm.OpenScript(const FileName: string);
var
  Recent: TStringList;
  i: Integer;
begin
  FEditorScript.Lines.LoadFromFile(FileName);

  Recent := LoadRecent();
  try
    i := Recent.IndexOf(FileName);
    if (i > -1) then
      Recent.Delete(i);
    Recent.Insert(0, FileName);
    while (Recent.Count > 10) do
      Recent.Delete(Recent.Count - 1);
    Recent.SaveToFile(AppFolder() + 'recent.txt');
  finally
    Recent.Free();
  end;
end;

procedure TMainForm.MenuOpen(Sender: TObject);
var
  Dialog: TOpenDialog;
  Recent: TStringList;
begin
  Dialog := TOpenDialog.Create(Self);
  Recent := LoadRecent();
  try
    Dialog.Title := 'Open a script';
    Dialog.Filter := 'Lape scripts (*.lap)|*.lap|All files (*.*)|*.*';
    Dialog.Options := Dialog.Options + [ofFileMustExist];
    if (Recent.Count > 0) then
      Dialog.InitialDir := ExtractFileDir(Recent[0])
    else if DirectoryExists(TestsFolder()) then
      Dialog.InitialDir := TestsFolder();
    if Dialog.Execute() then
      OpenScript(Dialog.FileName);
  finally
    Recent.Free();
    Dialog.Free();
  end;
end;

procedure TMainForm.MenuOpenRecent(Sender: TObject);
begin
  OpenScript(TMenuItem(Sender).Hint);
end;

procedure TMainForm.MenuResetDefault(Sender: TObject);
begin
  FEditorScript.Lines.Text := DefaultScript;
end;

procedure TMainForm.WriteHint(Sender: TLapeCompilerBase; Msg: lpString);
begin
  AddLine(string(Msg));
end;

procedure TMainForm.AppendOutput(s: string);
var
  EndPos: TPoint;
begin
  // Inserting into an editor with no lines at all adds an extra one.
  if (FEditorOutput.Lines.Count = 0) then
    FEditorOutput.Lines.Add('');
  EndPos := Classes.Point(Length(FEditorOutput.Lines[FEditorOutput.Lines.Count - 1]) + 1, FEditorOutput.Lines.Count);
  FEditorOutput.TextBetweenPointsEx[EndPos, EndPos, scamEnd] := s;
end;

procedure TMainForm.AddLine(s: string);
begin
  if (FEditorOutput.Lines.Count > 0) and (FEditorOutput.Lines[FEditorOutput.Lines.Count - 1] <> '') then
    AppendOutput(LineEnding);
  AppendOutput(s + LineEnding);
end;

procedure TMainForm.BtnRunClick(Sender: TObject);
var
  Compiler: TLapeCompiler;
  t: Double;
begin
  FEditorOutput.Lines.Clear();
  FCompileErrorLine := 0;
  Compiler := nil;
  try
    try
      Compiler := CreateCompiler();
      Compiler.OnHint := @WriteHint;

      t := HighResolutionTime();
      if (not Compiler.Compile()) then
      begin
        AddLine('Compiling failed');
        Exit;
      end;
      AddLine(Format('Compiling took: %.2f ms', [HighResolutionTime() - t]));
      AddDecompiled(Compiler);

      t := HighResolutionTime();
      with TLapeCodeRunner.Create(Compiler.Emitter) do
      try
        Run();
      finally
        Free();
      end;
      AddLine(Format('Running took: %.2f ms', [HighResolutionTime() - t]));
    except
      on E: lpException do
      begin
        if (E.DocPos.FileName = ScriptName) then
          FCompileErrorLine := E.DocPos.Line;
        AddLine(string(E.Message));
        if (E.Hint <> '') then
          AddLine(string(E.Hint));
        if (E.StackTrace <> '') then
          AddLine(string(E.StackTrace));
      end;
      on E: Exception do
        AddLine(E.ClassName + ': ' + E.Message);
    end;
  finally
    Compiler.Free();
    FEditorScript.Invalidate();
  end;
end;

procedure TMainForm.BtnBuildClick(Sender: TObject);
begin
  if FProcess.Running then
    Exit;
  FEditorOutput.Lines.Clear();

  FProcess.Executable := 'C:/lazarus/lazbuild.exe';
  if (not FileExists(FProcess.Executable)) then
  begin
    AddLine('Cannot find lazbuild: ' + FProcess.Executable);
    Exit;
  end;

  FBench := (Sender = FBtnBench);
  if FBench then
    AddLine('Building LapeTest (optimized)...')
  else
    AddLine('Building LapeTest...');
  FBuildOutput := '';
  FBuilding := True;
  FProcess.CurrentDirectory := TestsFolder() + 'RunTests';
  FProcess.Parameters.Clear();
  FProcess.Parameters.Add('-B');
  if FBench then
  begin
    FProcess.Parameters.Add('--opt=-O3');
    FProcess.Parameters.Add('--opt=-Sa-');
  end;
  FProcess.Parameters.Add(FProcess.CurrentDirectory + PathDelim + 'LapeTest.lpi');
  FProcess.Execute();
end;

procedure TMainForm.ProcessReadData(Sender: TObject);
var
  Data: String;
begin
  Data := '';
  SetLength(Data, FProcess.PipeBufferSize);
  SetLength(Data, FProcess.Output.Read(Data[1], Length(Data)));
  if FBuilding then
    FBuildOutput := FBuildOutput + Data
  else if (Data <> '') then
    AppendOutput(Data);
end;

procedure TMainForm.ProcessTerminate(Sender: TObject);
var
  Lines: TStringList;
  Line: string;
begin
  ProcessReadData(Sender);
  if (not FBuilding) then
    Exit;
  FBuilding := False;

  if (FProcess.ExitCode <> 0) then
  begin
    AddLine('Building LapeTest failed:');
    Lines := TStringList.Create();
    try
      Lines.Text := FBuildOutput;
      for Line in Lines do
        if (Pos('Error', Line) > 0) or (Pos('Fatal', Line) > 0) then
          AddLine(Line);
    finally
      Lines.Free();
    end;
  end
  else
  begin
    AddLine('Built LapeTest');

    FProcess.Executable := FProcess.CurrentDirectory + PathDelim + 'LapeTest.exe';
    FProcess.Parameters.Clear();
    if FBench then
    begin
      FProcess.Parameters.Add('-f');
      FProcess.Parameters.Add('../Bench');
    end;
    FProcess.Execute();
  end;
end;

{$IF DEFINED(MSWINDOWS) AND DECLARED(LoadFFI)}
initialization
  if (not FFILoaded()) then
    LoadFFI(
    {$IFDEF Win32}
    'extensions\ffi\bin\win32'
    {$ELSE}
    'extensions\ffi\bin\win64'
    {$ENDIF}
    );
{$ENDIF}
end.

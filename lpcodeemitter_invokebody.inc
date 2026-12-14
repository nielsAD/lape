{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Invoke bodies for emitter class.
}
{%MainUnit lpcodeemitter.pas}

function TLapeCodeEmitterBase._IncCall_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocIncCall_Var, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Var));
  with POC_Invoke_Var(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffset, @VOffset);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Var));
end;

function TLapeCodeEmitterBase._IncCall_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocIncCall_PVar, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_PVar));
  with POC_Invoke_PVar(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffset, @VOffset);
    _PointerOffset(APOffset, @POffset);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_PVar));
end;

function TLapeCodeEmitterBase._IncCall_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocIncCall_Ptr, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Ptr));
  with POC_Invoke_Ptr(@FCode[Offset])^ do begin
    _Pointer(APtr, @Ptr);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Ptr));
end;

function TLapeCodeEmitterBase._InvokeImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := _IncCall_Var(AVOffset, AParamSize, AAOffset, Offset, Pos);
  Result := _op(ocInvokeImported_Var, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := _IncCall_PVar(AVOffset, APOffset, AParamSize, AAOffset, Offset, Pos);
  Result := _op(ocInvokeImported_PVar, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
var
  o: Integer;
begin
  o := _IncCall_Ptr(APtr, AParamSize, AAOffset, Offset, Pos);
  Result := _op(ocInvokeImported_Ptr, o, Pos);
end;

function TLapeCodeEmitterBase._InvokeImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Var_Var, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Var_Var));
  with POC_Invoke_Var_Var(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Var_Var));
end;

function TLapeCodeEmitterBase._InvokeImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Var_PVar, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Var_PVar));
  with POC_Invoke_Var_PVar(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Var_PVar));
end;

function TLapeCodeEmitterBase._InvokeImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Var_Ptr, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Var_Ptr));
  with POC_Invoke_Var_Ptr(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Var_Ptr));
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_PVar_Var, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_PVar_Var));
  with POC_Invoke_PVar_Var(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_PVar_Var));
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_PVar_PVar, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_PVar_PVar));
  with POC_Invoke_PVar_PVar(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_PVar_PVar));
end;

function TLapeCodeEmitterBase._InvokeImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_PVar_Ptr, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_PVar_Ptr));
  with POC_Invoke_PVar_Ptr(@FCode[Offset])^ do begin
    _VarStackOffset(AVOffsetS, @VOffsetS);
    _PointerOffset(APOffsetS, @POffsetS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_PVar_Ptr));
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Ptr_Var, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Ptr_Var));
  with POC_Invoke_Ptr_Var(@FCode[Offset])^ do begin
    _Pointer(APtrS, @PtrS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Ptr_Var));
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Ptr_PVar, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Ptr_PVar));
  with POC_Invoke_Ptr_PVar(@FCode[Offset])^ do begin
    _Pointer(APtrS, @PtrS);
    _VarStackOffset(AVOffsetD, @VOffsetD);
    _PointerOffset(APOffsetD, @POffsetD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Ptr_PVar));
end;

function TLapeCodeEmitterBase._InvokeImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocInvokeImported_Ptr_Ptr, Offset, Pos);
  CheckOffset(Offset, SizeOf(TOC_Invoke_Ptr_Ptr));
  with POC_Invoke_Ptr_Ptr(@FCode[Offset])^ do begin
    _Pointer(APtrS, @PtrS);
    _Pointer(APtrD, @PtrD);
    _ParamSize(AParamSize, @ParamSize);
    _VarStackOffset(AAOffset, @AOffset);
  end;
  Inc(Offset, SizeOf(TOC_Invoke_Ptr_Ptr));
end;


function TLapeCodeEmitterBase._IncCall_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _IncCall_Var(AVOffset, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._IncCall_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _IncCall_PVar(AVOffset, APOffset, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._IncCall_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _IncCall_Ptr(APtr, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Var(AVOffset, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_PVar(AVOffset, APOffset, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Ptr(APtr, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Var_Var(AVOffsetS, AVOffsetD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Var_PVar(AVOffsetS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Var_Ptr(AVOffsetS, APtrD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_PVar_Var(AVOffsetS, APOffsetS, AVOffsetD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_PVar_PVar(AVOffsetS, APOffsetS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_PVar_Ptr(AVOffsetS, APOffsetS, APtrD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Ptr_Var(APtrS, AVOffsetD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Ptr_PVar(APtrS, AVOffsetD, APOffsetD, AParamSize, AAOffset, o, Pos); end;
function TLapeCodeEmitterBase._InvokeImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InvokeImported_Ptr_Ptr(APtrS, APtrD, AParamSize, AAOffset, o, Pos); end;

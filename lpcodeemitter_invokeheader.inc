{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Invoke headers for emitter class.
}
{%MainUnit lpcodeemitter.pas}

function _IncCall_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _IncCall_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _IncCall_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;

function _IncCall_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _IncCall_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _IncCall_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var(AVOffset: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar(AVOffset: TVarStackOffset; APOffset: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr(APtr: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var_Var(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var_PVar(AVOffsetS: TVarStackOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Var_Ptr(AVOffsetS: TVarStackOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar_Var(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar_PVar(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_PVar_Ptr(AVOffsetS: TVarStackOffset; APOffsetS: TPointerOffset; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr_Var(APtrS: Pointer; AVOffsetD: TVarStackOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr_PVar(APtrS: Pointer; AVOffsetD: TVarStackOffset; APOffsetD: TPointerOffset; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
function _InvokeImported_Ptr_Ptr(APtrS: Pointer; APtrD: Pointer; AParamSize: TParamSize; AAOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;

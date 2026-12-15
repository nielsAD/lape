{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Bytecode emitter.
}
unit lpcodeemitter;

{$I lape.inc}

interface

uses
  Classes, SysUtils,
  lptypes, lpinterpreter_types, lpparser;

type
  PLapeEvalProc = ^TLapeEvalProc;

  TLapeCodeEmitterBase = class(TLapeBaseClass)
  protected
  type
    // A code position stored outside the code (a method's start), moved by adjustCodePointers when code before it is
    // deleted. Name is the method's name, for stack traces.
    TCodePointer = record
      Ptr: PCodePos;
      Name: lpString;
    end;

    TCodeDocPos = record
      CodeOffset: Integer;
      DocPos: TDocPos;
    end;
  protected
    FCode: TCodeArray;
    FCodePtr: PByte;
    FCodeCur: Integer;
    FCodePointers: array of TCodePointer;
    FCodePointerCount: Integer;
    // Each instruction's script position is kept beside the code, not in it: FCodeDocPos has an entry per instruction,
    // sorted by code offset.
    FCodeDocPos: array of TCodeDocPos;
    FCodeDocPosCount: Integer;

    procedure _Int8(v: Int8; Pos: PInt8); overload; virtual;
    procedure _UInt8(v: UInt8; Pos: PUInt8); overload; virtual;
    procedure _Int16(v: Int16; Pos: PInt16); overload; virtual;
    procedure _UInt16(v: UInt16; Pos: PUInt16); overload; virtual;
    procedure _Int32(v: Int32; Pos: PInt32); overload; virtual;
    procedure _UInt32(v: UInt32; Pos: PUInt32); overload; virtual;
    procedure _Int64(v: Int64; Pos: PInt64); overload; virtual;
    procedure _UInt64(v: UInt64; Pos: PUInt64); overload; virtual;
    procedure _Pointer(v: Pointer; Pos: PPointer); overload; virtual;

    procedure _Opcode(v: opCode; Pos: opCodeP); overload; virtual;
    procedure _CodePos(v: TCodePos; Pos: PCodePos); overload; virtual;
    procedure _CodeOffset(v: TCodeOffset; Pos: PCodeOffset); overload; virtual;

    procedure _EvalProc(v: TLapeEvalProc; Pos: PLapeEvalProc); overload; virtual;
    procedure _StackOffset(v: TStackOffset; Pos: PStackOffset); overload; virtual;
    procedure _VarStackOffset(v: TVarStackOffset; Pos: PVarStackOffset); overload; virtual;
    procedure _PointerOffset(v: TPointerOffset; Pos: PPointerOffset); overload; virtual;
    procedure _ParamSize(v: TParamSize; Pos: PParamSize); overload; virtual;

    function findCodeDocPos(CodeOffset: Integer; out Index: Integer): Boolean;
    procedure setCodeDocPos(CodeOffset: Integer; Pos: PDocPos);
    function GetCodePointerName(CodePos: TCodePos): lpString;
  public
    FullEmit: Boolean;

    constructor Create; override;
    destructor Destroy; override;
    procedure Reset; virtual;

    function addCodePointer(p: PCodePos; Name: lpString = ''): Integer; virtual;
    procedure adjustCodePointers(Pos, Offset: Integer); virtual;

    procedure Delete(StartOffset, Len: Integer); overload; virtual;
    procedure Delete(StartOffset, Len: Integer; var Offset: Integer); overload; virtual;

    procedure EnsureCodeGrowth(Len: Integer); virtual;
    function getCodeOffset(Offset: Integer): Integer; virtual;
    function CheckOffset(var Offset: Integer; Len: Word = 0): Integer; overload; virtual;
    function CheckOffset(Len: Word = 0): Integer; overload; virtual;

    function _Int8(v: Int8; var Offset: Integer): Integer; overload; virtual;
    function _UInt8(v: UInt8; var Offset: Integer): Integer; overload; virtual;
    function _Int16(v: Int16; var Offset: Integer): Integer; overload; virtual;
    function _UInt16(v: UInt16; var Offset: Integer): Integer; overload; virtual;
    function _Int32(v: Int32; var Offset: Integer): Integer; overload; virtual;
    function _UInt32(v: UInt32; var Offset: Integer): Integer; overload; virtual;
    function _Int64(v: Int64; var Offset: Integer): Integer; overload; virtual;
    function _UInt64(v: UInt64; var Offset: Integer): Integer; overload; virtual;
    function _Pointer(v: Pointer; var Offset: Integer): Integer; overload; virtual;

    function _Opcode(v: opCode; var Offset: Integer): Integer; overload; virtual;
    function _CodePos(v: TCodePos; var Offset: Integer): Integer; overload; virtual;
    function _CodeOffset(v: TCodeOffset; var Offset: Integer): Integer; overload; virtual;

    function _EvalProc(v: TLapeEvalProc; var Offset: Integer): Integer; overload; virtual;
    function _StackOffset(v: TStackOffset; var Offset: Integer): Integer; overload; virtual;
    function _VarStackOffset(v: TVarStackOffset; var Offset: Integer): Integer; overload; virtual;
    function _PointerOffset(v: TPointerOffset; var Offset: Integer): Integer; overload; virtual;
    function _ParamSize(v: TParamSize; var Offset: Integer): Integer; overload; virtual;

    // The script position of the instruction that starts at CodeOffset, or nil. It points into the table, so it's valid
    // until code is next emitted or deleted.
    function DocPosAt(CodeOffset: Integer): PDocPos;

    function _op(op: opCode; Size: Word; var Offset: Integer; Pos: PDocPos = nil): Integer;
    function _VarOperand(op: opCode; AVar: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;

    function _InterpreterCall(Op: opCode; AResult, AParam: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _InterpreterCall(Op: opCode; AResult, AParam: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _ReRaiseException(var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _ReRaiseException(Pos: PDocPos = nil): Integer; overload;
    function _Frame(ASize: TStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Frame(ASize: TStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _JmpVar(ATarget: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _JmpVar(ATarget: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Halt(var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Halt(Pos: PDocPos = nil): Integer; overload;
    function _JmpSafeR(Jmp: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _JmpSafeR(Jmp: TCodeOffset; Pos: PDocPos = nil): Integer; overload;

    function _IncTry(AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _IncTry(AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset; Pos: PDocPos = nil): Integer; overload;
    function _EndTry(var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _EndTry(Pos: PDocPos = nil): Integer; overload;

    function _DecCall_EndTry(var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _DecCall_EndTry(Pos: PDocPos = nil): Integer; overload;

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
    function _JmpR(Jmp: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _JmpR(Jmp: TCodeOffset; Pos: PDocPos = nil): Integer; overload;

    function _JmpR_Var(op: opCode; Jmp: TCodeOffset; AVarStackOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos): Integer;
    function _JmpR_Ptr(op: opCode; Jmp: TCodeOffset; APtr: Pointer; var Offset: Integer; Pos: PDocPos): Integer;
    function _JmpR_PVar(op: opCode; Jmp: TCodeOffset; AVarStackOffset: TVarStackOffset; APointerOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos): Integer;

    //jump relative if
    function _JmpRIf_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIf_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    //jump relative if not
    function _JmpRIfNot_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIfNot_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;

    function _JmpRIf_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIf_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIf_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;

    function _JmpRIfNot_Var(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIfNot_Ptr(Jmp: TCodeOffset; Ptr: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _JmpRIfNot_PVar(Jmp: TCodeOffset; VarStackOffset: TVarStackOffset; PointerOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PtrL_PtrR(AProc: TLapeEvalProc; APtrD, APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PtrL_VarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PtrL_PVarR(AProc: TLapeEvalProc; APtrD, APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_VarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_VarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_VarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PVarL_PtrR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PVarL_VarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PtrD_PVarL_PVarR(AProc: TLapeEvalProc; APtrD: Pointer; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__VarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD, AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL, APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PtrL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL, APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PtrL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PtrL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; APtrL: Pointer; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_VarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_VarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_VarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL, AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PVarL_PtrR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; APtrR: Pointer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PVarL_VarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; var Offset: Integer; Pos: PDocPos = nil): Integer; overload;
    function _Eval__PVarD_PVarL_PVarR(AProc: TLapeEvalProc; AVOffsetD: TVarStackOffset; APDestOffset: TPointerOffset; AVOffsetL: TVarStackOffset; APLeftOffset: TPointerOffset; AVOffsetR: TVarStackOffset; APRightOffset: TPointerOffset; Pos: PDocPos = nil): Integer; overload;

    property Code: PByte read FCodePtr;
    property CodeLen: Integer read FCodeCur;

    property CodePointerName[Pos: TCodePos]: lpString read GetCodePointerName;
  end;

implementation

uses
  lpmessages;

procedure TLapeCodeEmitterBase._Int8(v: Int8; Pos: PInt8);          begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt8(v: UInt8; Pos: PUInt8);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Int16(v: Int16; Pos: PInt16);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt16(v: UInt16; Pos: PUInt16);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Int32(v: Int32; Pos: PInt32);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt32(v: UInt32; Pos: PUInt32);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Int64(v: Int64; Pos: PInt64);       begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._UInt64(v: UInt64; Pos: PUInt64);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._Pointer(v: Pointer; Pos: PPointer); begin Pos^ := v; end;

procedure TLapeCodeEmitterBase._Opcode(v: opCode; Pos: opCodeP);              begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._CodePos(v: TCodePos; Pos: PCodePos);          begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._CodeOffset(v: TCodeOffset; Pos: PCodeOffset); begin Pos^ := v; end;

procedure TLapeCodeEmitterBase._EvalProc(v: TLapeEvalProc; Pos: PLapeEvalProc);           begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._VarStackOffset(v: TVarStackOffset; Pos: PVarStackOffset); begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._PointerOffset(v: TPointerOffset; Pos: PPointerOffset);    begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._StackOffset(v: TStackOffset; Pos: PStackOffset);          begin Pos^ := v; end;
procedure TLapeCodeEmitterBase._ParamSize(v: TParamSize; Pos: PParamSize);                begin Pos^ := v; end;

function TLapeCodeEmitterBase.findCodeDocPos(CodeOffset: Integer; out Index: Integer): Boolean;
var
  Lo, Hi, Mid: Integer;
begin
  Lo := 0;
  Hi := FCodeDocPosCount - 1;
  while (Lo <= Hi) do
  begin
    Mid := (Lo + Hi) div 2;
    if (FCodeDocPos[Mid].CodeOffset = CodeOffset) then
    begin
      Index := Mid;
      Exit(True);
    end;

    if (FCodeDocPos[Mid].CodeOffset < CodeOffset) then
      Lo := Mid + 1
    else
      Hi := Mid - 1;
  end;

  Index := Lo;
  Result := False;
end;

// Instructions are nearly always emitted at the end. One written over another (a placeholder filled in) takes over its
// entry.
procedure TLapeCodeEmitterBase.setCodeDocPos(CodeOffset: Integer; Pos: PDocPos);
var
  Index: Integer;
  DocPos: TDocPos;
begin
  if (Pos = nil) then
    DocPos := NullDocPos
  else
    DocPos := Pos^;

  if (FCodeDocPosCount = 0) or (FCodeDocPos[FCodeDocPosCount - 1].CodeOffset < CodeOffset) then
    Index := FCodeDocPosCount
  else if findCodeDocPos(CodeOffset, Index) then
  begin
    FCodeDocPos[Index].DocPos := DocPos;
    Exit;
  end;

  if (FCodeDocPosCount = Length(FCodeDocPos)) then
    SetLength(FCodeDocPos, 2 * FCodeDocPosCount + 1024);
  if (Index < FCodeDocPosCount) then
  begin
    // The last entry's slot past the count is empty or a stale copy: finalize it before Move writes over it. Move then
    // leaves Index sharing its FileName with Index + 1 without a reference, so it's cleared rather than assigned over.
    Finalize(FCodeDocPos[FCodeDocPosCount]);
    Move(FCodeDocPos[Index], FCodeDocPos[Index + 1], (FCodeDocPosCount - Index) * SizeOf(TCodeDocPos));
    FillChar(FCodeDocPos[Index], SizeOf(TCodeDocPos), 0);
  end;

  FCodeDocPos[Index].CodeOffset := CodeOffset;
  FCodeDocPos[Index].DocPos := DocPos;
  Inc(FCodeDocPosCount);
end;

function TLapeCodeEmitterBase.DocPosAt(CodeOffset: Integer): PDocPos;
var
  Index: Integer;
begin
  if findCodeDocPos(CodeOffset, Index) then
    Result := @FCodeDocPos[Index].DocPos
  else
    Result := nil;
end;

function TLapeCodeEmitterBase.GetCodePointerName(CodePos: TCodePos): lpString;
var
  i: Integer;
begin
  for i := 0 to FCodePointerCount - 1 do
    if (FCodePointers[i].Ptr^ = CodePos) then
    begin
      Result := FCodePointers[i].Name;
      Exit;
    end;

  Result := '';
end;

constructor TLapeCodeEmitterBase.Create;
begin
  inherited;

  FullEmit := True;
  Reset();
end;

destructor TLapeCodeEmitterBase.Destroy;
begin
  Reset();

  inherited;
end;

procedure TLapeCodeEmitterBase.Reset;
begin
  FCodeCur := 0;
  FCodePointers := nil;
  FCodePointerCount := 0;
  FCodeDocPos := nil;
  FCodeDocPosCount := 0;
  
  EnsureCodeGrowth(0);
end;

function TLapeCodeEmitterBase.addCodePointer(p: PCodePos; Name: lpString): Integer;
begin
  if (p = nil) then
    Exit(-1);

  if (FCodePointerCount = Length(FCodePointers)) then
    SetLength(FCodePointers, 2 * FCodePointerCount + 64);
  FCodePointers[FCodePointerCount].Ptr := p;
  FCodePointers[FCodePointerCount].Name := Name;
  Result := FCodePointerCount;
  Inc(FCodePointerCount);
end;

procedure TLapeCodeEmitterBase.adjustCodePointers(Pos, Offset: Integer);
var
  i: Integer;
begin
  for i := 0 to FCodePointerCount - 1 do
    if (Integer(FCodePointers[i].Ptr^) > Pos) then
      Inc(FCodePointers[i].Ptr^, Offset);
end;

procedure TLapeCodeEmitterBase.Delete(StartOffset, Len: Integer);
var
  i, Kept: Integer;
begin
  if (Len <= 0) or (StartOffset < 0) or (StartOffset + Len > FCodeCur) then
    Exit;
  for i := StartOffset + Len to FCodeCur - 1 do
    FCode[i - Len] := FCode[i];

  Dec(FCodeCur, Len);
  adjustCodePointers(StartOffset, -Len);

  findCodeDocPos(StartOffset, Kept);
  for i := Kept to FCodeDocPosCount - 1 do
    if (FCodeDocPos[i].CodeOffset >= StartOffset + Len) then
    begin
      FCodeDocPos[Kept].CodeOffset := FCodeDocPos[i].CodeOffset - Len;
      FCodeDocPos[Kept].DocPos := FCodeDocPos[i].DocPos;
      Inc(Kept);
    end;
  FCodeDocPosCount := Kept;
end;

procedure TLapeCodeEmitterBase.Delete(StartOffset, Len: Integer; var Offset: Integer);
begin
  Delete(StartOffset, Len);
  if (Offset > StartOffset) then
    Dec(Offset, Len);
end;

procedure TLapeCodeEmitterBase.EnsureCodeGrowth(Len: Integer);
begin
  if (FCodeCur + Len >= Length(FCode)) then
  begin
    if (Length(FCode) = 0) then
      SetLength(FCode, 32768)
    else
      SetLength(FCode, Length(FCode) * 2);

    FCodePtr := @FCode[0];
  end;
end;

function TLapeCodeEmitterBase.getCodeOffset(Offset: Integer): Integer;
begin
  if (Offset < 0) then
    Result := 0
  else
    Result := Offset;
end;

function TLapeCodeEmitterBase.CheckOffset(var Offset: Integer; Len: Word = 0): Integer;
begin
  if (Offset < 0) or (Offset + Len > FCodeCur) then
  begin
    Offset := FCodeCur;
    EnsureCodeGrowth(Len);
    Inc(FCodeCur, Len);
  end;

  Result := Offset;
end;

function TLapeCodeEmitterBase._Int8(v: Int8; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(Int8));
  _Int8(v, @FCode[Offset]);
  Inc(Offset, SizeOf(Int8));
end;

function TLapeCodeEmitterBase._UInt8(v: UInt8; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(UInt8));
  _UInt8(v, @FCode[Offset]);
  Inc(Offset, SizeOf(UInt8));
end;

function TLapeCodeEmitterBase._Int16(v: Int16; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(Int16));
  _Int16(v, @FCode[Offset]);
  Inc(Offset, SizeOf(Int16));
end;

function TLapeCodeEmitterBase._UInt16(v: UInt16; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(UInt16));
  _UInt16(v, @FCode[Offset]);
  Inc(Offset, SizeOf(UInt16));
end;

function TLapeCodeEmitterBase._Int32(v: Int32; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(Int32));
  _Int32(v, @FCode[Offset]);
  Inc(Offset, SizeOf(Int32));
end;

function TLapeCodeEmitterBase._UInt32(v: UInt32; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(UInt32));
  _UInt32(v, @FCode[Offset]);
  Inc(Offset, SizeOf(UInt32));
end;

function TLapeCodeEmitterBase._Int64(v: Int64; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(Int64));
  _Int64(v, @FCode[Offset]);
  Inc(Offset, SizeOf(Int64));
end;

function TLapeCodeEmitterBase._UInt64(v: UInt64; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(UInt64));
  _UInt64(v, @FCode[Offset]);
  Inc(Offset, SizeOf(UInt64));
end;

function TLapeCodeEmitterBase._Pointer(v: Pointer; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(Pointer));
  _Pointer(v, @FCode[Offset]);
  Inc(Offset, SizeOf(Pointer));
end;

function TLapeCodeEmitterBase._Opcode(v: opCode; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(opCode));
  _Opcode(v, @FCode[Offset]);
  Inc(Offset, SizeOf(opCode));
end;

function TLapeCodeEmitterBase._CodePos(v: TCodePos; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(TCodePos));
  _CodePos(v, @FCode[Offset]);
  Inc(Offset, SizeOf(TCodePos));
end;

function TLapeCodeEmitterBase._CodeOffset(v: TCodeOffset; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(TCodeOffset));
  _CodeOffset(v, @FCode[Offset]);
  Inc(Offset, SizeOf(TCodeOffset));
end;

function TLapeCodeEmitterBase._EvalProc(v: TLapeEvalProc; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(TLapeEvalProc));
  _EvalProc(v, @FCode[Offset]);
  Inc(Offset, SizeOf(TLapeEvalProc));
end;

function TLapeCodeEmitterBase._StackOffset(v: TStackOffset; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(TStackOffset));
  _StackOffset(v, @FCode[Offset]);
  Inc(Offset, SizeOf(TStackOffset));
end;

function TLapeCodeEmitterBase._VarStackOffset(v: TVarStackOffset; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(TVarStackOffset));
  _VarStackOffset(v, @FCode[Offset]);
  Inc(Offset, SizeOf(TVarStackOffset));
end;

function TLapeCodeEmitterBase._PointerOffset(v: TPointerOffset; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(TVarStackOffset));
  _PointerOffset(v, @FCode[Offset]);
  Inc(Offset, SizeOf(TPointerOffset));
end;

function TLapeCodeEmitterBase._ParamSize(v: TParamSize; var Offset: Integer): Integer;
begin
  Result := CheckOffset(Offset, SizeOf(TParamSize));
  _ParamSize(v, @FCode[Offset]);
  Inc(Offset, SizeOf(TParamSize));
end;

function TLapeCodeEmitterBase._op(op: opCode; Size: Word; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := CheckOffset(Offset, Size);
  _Opcode(op, @FCode[Result]);
  setCodeDocPos(Result, Pos);
  Inc(Offset, Size);
end;

function TLapeCodeEmitterBase._VarOperand(op: opCode; AVar: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(op, SizeOf(TOC_VarOperand), Offset, Pos);
  with POC_VarOperand(@FCode[Result])^ do
    _VarStackOffset(AVar, @VOffset);
end;

function TLapeCodeEmitterBase._InterpreterCall(Op: opCode; AResult, AParam: TVarStackOffset; var Offset: Integer; Pos: PDocPos): Integer;
begin
  Assert(Op in [ocExceptionMessage..ocCallStack]);
  Result := _op(Op, SizeOf(TOC_InterpreterCall), Offset, Pos);
  with POC_InterpreterCall(@FCode[Result])^ do
  begin
    _VarStackOffset(AResult, @VOffsetD);
    _VarStackOffset(AParam, @VOffsetS);
  end;
end;


function TLapeCodeEmitterBase._ReRaiseException(var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocReRaiseException, SizeOf(TOC_None), Offset, Pos);
end;

function TLapeCodeEmitterBase._Frame(ASize: TStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocFrame, SizeOf(TOC_Frame), Offset, Pos);
  POC_Frame(@FCode[Result])^.Size := ASize;
end;

function TLapeCodeEmitterBase._JmpVar(ATarget: TVarStackOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _VarOperand(ocJmpVar, ATarget, Offset, Pos);
end;

function TLapeCodeEmitterBase._Halt(var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocHalt, SizeOf(TOC_None), Offset, Pos);
end;

function TLapeCodeEmitterBase._JmpSafeR(Jmp: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocJmpSafeR, SizeOf(TOC_JmpR), Offset, Pos);
  POC_JmpR(@FCode[Result])^.Offset := Jmp;
end;

function TLapeCodeEmitterBase._IncTry(AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset; var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocIncTry, SizeOf(TOC_IncTry), Offset, Pos);
  with POC_IncTry(@FCode[Result])^ do
  begin
    _CodeOffset(AJmpExcept, @JmpExcept);
    _CodeOffset(AJmpFinally, @JmpFinally);
    _CodeOffset(AJmpEnd, @JmpEnd);
  end;
end;

function TLapeCodeEmitterBase._EndTry(var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocEndTry, SizeOf(TOC_None), Offset, Pos);
end;

function TLapeCodeEmitterBase._DecCall_EndTry(var Offset: Integer; Pos: PDocPos = nil): Integer;
begin
  Result := _op(ocDecCall_EndTry, SizeOf(TOC_None), Offset, Pos);
end;

function TLapeCodeEmitterBase.CheckOffset(Len: Word = 0): Integer;
  var o: Integer; begin o := -1; Result := CheckOffset(o, Len); end;
function TLapeCodeEmitterBase._InterpreterCall(Op: opCode; AResult, AParam: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _InterpreterCall(Op, AResult, AParam, o, Pos); end;
function TLapeCodeEmitterBase._ReRaiseException(Pos: PDocPos): Integer;
  var o: Integer; begin o := -1; Result := _ReRaiseException(o, Pos); end;
function TLapeCodeEmitterBase._Frame(ASize: TStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _Frame(ASize, o, Pos); end;
function TLapeCodeEmitterBase._JmpVar(ATarget: TVarStackOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpVar(ATarget, o, Pos); end;
function TLapeCodeEmitterBase._Halt(Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _Halt(o, Pos); end;
function TLapeCodeEmitterBase._JmpSafeR(Jmp: TCodeOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _JmpSafeR(Jmp, o, Pos); end;

function TLapeCodeEmitterBase._IncTry(AJmpExcept, AJmpFinally, AJmpEnd: TCodeOffset; Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _IncTry(AJmpExcept, AJmpFinally, AJmpEnd, o, Pos); end;
function TLapeCodeEmitterBase._EndTry(Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _EndTry(o, Pos); end;

function TLapeCodeEmitterBase._DecCall_EndTry(Pos: PDocPos = nil): Integer;
  var o: Integer; begin o := -1; Result := _DecCall_EndTry(o, Pos); end;

{$I lpcodeemitter_instructions.inc}

end.


{
  Author: Niels A.D
  Project: Lape (https://github.com/nielsAD/lape)
  License: Mozilla Public License (http://mozilla.org/MPL/2.0) 

  Extra evalulation methods that do more than basic ops.
}
unit lpeval_extra;

{$I lape.inc}

interface

uses
  Classes, SysUtils,
  lptypes, lpmessages;

const
  LapePointerIndexEvalSizes = [4, 8, 16, 24, 32];
  LapeIncDecEvalSizes = [1, 2, 4, 8];
  LapeDynArrayIndexEvalSizes = [1, 2, 4, 8, 12, 16, 24, 32];

function getEvalProc_DynArrayRangeCheck(IndexType: ELapeBaseType): TLapeEvalProc;
function getEvalProc_PointerIndex(Size: Integer; IndexType: ELapeBaseType): TLapeEvalProc;
function getEvalProc_DynArrayIndex(Size: Integer; IndexType: ELapeBaseType): TLapeEvalProc;
function getEvalProc_RangeCheck(IndexType: ELapeBaseType): TLapeEvalProc;
function getEvalProc_StringIndex(StringType: ELapeBaseType; Unique: Boolean; IndexType: ELapeBaseType): TLapeEvalProc;
function getEvalProc_Inc(Size: Integer; CountType: ELapeBaseType): TLapeEvalProc;
function getEvalProc_Dec(Size: Integer; CountType: ELapeBaseType): TLapeEvalProc;

implementation

{$RangeChecks Off}
{$OverflowChecks Off}

// Note: in dynarray headers FPC stores high and Delphi stores length

procedure lpeDynArrayRangeCheck_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or ((PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1])) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
end;

procedure lpeDynArrayRangeCheck_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
end;

procedure lpeDynArrayRangeCheck_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or ((PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1])) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
end;

procedure lpeDynArrayRangeCheck_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
end;

procedure lpeDynArrayRangeCheck_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or ((PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1])) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
end;

procedure lpeDynArrayRangeCheck_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
end;

procedure lpeDynArrayRangeCheck_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or ((PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1])) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
end;

procedure lpeDynArrayRangeCheck_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
end;

// index by 4
procedure lpePointerIndexBy4_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 4);
end;

procedure lpePointerIndexBy4_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 4);
end;

procedure lpePointerIndexBy4_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 4);
end;

procedure lpePointerIndexBy4_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 4);
end;

procedure lpePointerIndexBy4_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 4);
end;

procedure lpePointerIndexBy4_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 4);
end;

procedure lpePointerIndexBy4_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 4);
end;

procedure lpePointerIndexBy4_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 4);
end;

// index by 8
procedure lpePointerIndexBy8_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 8);
end;

procedure lpePointerIndexBy8_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 8);
end;

procedure lpePointerIndexBy8_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 8);
end;

procedure lpePointerIndexBy8_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 8);
end;

procedure lpePointerIndexBy8_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 8);
end;

procedure lpePointerIndexBy8_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 8);
end;

procedure lpePointerIndexBy8_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 8);
end;

procedure lpePointerIndexBy8_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 8);
end;

// index by 16
procedure lpePointerIndexBy16_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 16);
end;

procedure lpePointerIndexBy16_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 16);
end;

procedure lpePointerIndexBy16_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 16);
end;

procedure lpePointerIndexBy16_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 16);
end;

procedure lpePointerIndexBy16_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 16);
end;

procedure lpePointerIndexBy16_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 16);
end;

procedure lpePointerIndexBy16_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 16);
end;

procedure lpePointerIndexBy16_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 16);
end;

// index by 24
procedure lpePointerIndexBy24_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 24);
end;

procedure lpePointerIndexBy24_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 24);
end;

procedure lpePointerIndexBy24_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 24);
end;

procedure lpePointerIndexBy24_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 24);
end;

procedure lpePointerIndexBy24_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 24);
end;

procedure lpePointerIndexBy24_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 24);
end;

procedure lpePointerIndexBy24_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 24);
end;

procedure lpePointerIndexBy24_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 24);
end;

// index by 32
procedure lpePointerIndexBy32_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 32);
end;

procedure lpePointerIndexBy32_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 32);
end;

procedure lpePointerIndexBy32_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 32);
end;

procedure lpePointerIndexBy32_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 32);
end;

procedure lpePointerIndexBy32_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 32);
end;

procedure lpePointerIndexBy32_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 32);
end;

procedure lpePointerIndexBy32_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 32);
end;

procedure lpePointerIndexBy32_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 32);
end;

// inc by 1 byte
procedure lpeIncSize1_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PInt8(Right)^;
end;

procedure lpeIncSize1_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PUInt8(Right)^;
end;

procedure lpeIncSize1_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PInt16(Right)^;
end;

procedure lpeIncSize1_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PUInt16(Right)^;
end;

procedure lpeIncSize1_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PInt32(Right)^;
end;

procedure lpeIncSize1_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PUInt32(Right)^;
end;

procedure lpeIncSize1_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PInt64(Right)^;
end;

procedure lpeIncSize1_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ + PUInt64(Right)^;
end;

// inc by 2 bytes
procedure lpeIncSize2_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PInt8(Right)^;
end;

procedure lpeIncSize2_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PUInt8(Right)^;
end;

procedure lpeIncSize2_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PInt16(Right)^;
end;

procedure lpeIncSize2_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PUInt16(Right)^;
end;

procedure lpeIncSize2_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PInt32(Right)^;
end;

procedure lpeIncSize2_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PUInt32(Right)^;
end;

procedure lpeIncSize2_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PInt64(Right)^;
end;

procedure lpeIncSize2_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ + PUInt64(Right)^;
end;

// inc by 4 bytes
procedure lpeIncSize4_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PInt8(Right)^;
end;

procedure lpeIncSize4_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PUInt8(Right)^;
end;

procedure lpeIncSize4_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PInt16(Right)^;
end;

procedure lpeIncSize4_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PUInt16(Right)^;
end;

procedure lpeIncSize4_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PInt32(Right)^;
end;

procedure lpeIncSize4_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PUInt32(Right)^;
end;

procedure lpeIncSize4_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PInt64(Right)^;
end;

procedure lpeIncSize4_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ + PUInt64(Right)^;
end;

// inc by 8 bytes
procedure lpeIncSize8_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PInt8(Right)^;
end;

procedure lpeIncSize8_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PUInt8(Right)^;
end;

procedure lpeIncSize8_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PInt16(Right)^;
end;

procedure lpeIncSize8_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PUInt16(Right)^;
end;

procedure lpeIncSize8_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PInt32(Right)^;
end;

procedure lpeIncSize8_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PUInt32(Right)^;
end;

procedure lpeIncSize8_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PInt64(Right)^;
end;

procedure lpeIncSize8_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ + PUInt64(Right)^;
end;

// dec by 1 byte
procedure lpeDecSize1_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PInt8(Right)^;
end;

procedure lpeDecSize1_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PUInt8(Right)^;
end;

procedure lpeDecSize1_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PInt16(Right)^;
end;

procedure lpeDecSize1_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PUInt16(Right)^;
end;

procedure lpeDecSize1_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PInt32(Right)^;
end;

procedure lpeDecSize1_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PUInt32(Right)^;
end;

procedure lpeDecSize1_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PInt64(Right)^;
end;

procedure lpeDecSize1_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt8(Dest)^ := PUInt8(Left)^ - PUInt64(Right)^;
end;

// dec by 2 bytes
procedure lpeDecSize2_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PInt8(Right)^;
end;

procedure lpeDecSize2_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PUInt8(Right)^;
end;

procedure lpeDecSize2_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PInt16(Right)^;
end;

procedure lpeDecSize2_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PUInt16(Right)^;
end;

procedure lpeDecSize2_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PInt32(Right)^;
end;

procedure lpeDecSize2_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PUInt32(Right)^;
end;

procedure lpeDecSize2_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PInt64(Right)^;
end;

procedure lpeDecSize2_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt16(Dest)^ := PUInt16(Left)^ - PUInt64(Right)^;
end;

// dec by 4 bytes
procedure lpeDecSize4_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PInt8(Right)^;
end;

procedure lpeDecSize4_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PUInt8(Right)^;
end;

procedure lpeDecSize4_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PInt16(Right)^;
end;

procedure lpeDecSize4_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PUInt16(Right)^;
end;

procedure lpeDecSize4_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PInt32(Right)^;
end;

procedure lpeDecSize4_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PUInt32(Right)^;
end;

procedure lpeDecSize4_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PInt64(Right)^;
end;

procedure lpeDecSize4_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt32(Dest)^ := PUInt32(Left)^ - PUInt64(Right)^;
end;

// dec by 8 bytes
procedure lpeDecSize8_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PInt8(Right)^;
end;

procedure lpeDecSize8_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PUInt8(Right)^;
end;

procedure lpeDecSize8_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PInt16(Right)^;
end;

procedure lpeDecSize8_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PUInt16(Right)^;
end;

procedure lpeDecSize8_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PInt32(Right)^;
end;

procedure lpeDecSize8_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PUInt32(Right)^;
end;

procedure lpeDecSize8_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PInt64(Right)^;
end;

procedure lpeDecSize8_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  PUInt64(Dest)^ := PUInt64(Left)^ - PUInt64(Right)^;
end;

// dynarray index by 1
procedure lpeDynArrayIndexBy1_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 1);
end;

procedure lpeDynArrayIndexBy1_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 1);
end;

procedure lpeDynArrayIndexBy1_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 1);
end;

procedure lpeDynArrayIndexBy1_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 1);
end;

procedure lpeDynArrayIndexBy1_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 1);
end;

procedure lpeDynArrayIndexBy1_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 1);
end;

procedure lpeDynArrayIndexBy1_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 1);
end;

procedure lpeDynArrayIndexBy1_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 1);
end;

// dynarray index by 2
procedure lpeDynArrayIndexBy2_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 2);
end;

procedure lpeDynArrayIndexBy2_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 2);
end;

procedure lpeDynArrayIndexBy2_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 2);
end;

procedure lpeDynArrayIndexBy2_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 2);
end;

procedure lpeDynArrayIndexBy2_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 2);
end;

procedure lpeDynArrayIndexBy2_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 2);
end;

procedure lpeDynArrayIndexBy2_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 2);
end;

procedure lpeDynArrayIndexBy2_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 2);
end;

// dynarray index by 4
procedure lpeDynArrayIndexBy4_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 4);
end;

procedure lpeDynArrayIndexBy4_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 4);
end;

procedure lpeDynArrayIndexBy4_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 4);
end;

procedure lpeDynArrayIndexBy4_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 4);
end;

procedure lpeDynArrayIndexBy4_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 4);
end;

procedure lpeDynArrayIndexBy4_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 4);
end;

procedure lpeDynArrayIndexBy4_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 4);
end;

procedure lpeDynArrayIndexBy4_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 4);
end;

// dynarray index by 8
procedure lpeDynArrayIndexBy8_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 8);
end;

procedure lpeDynArrayIndexBy8_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 8);
end;

procedure lpeDynArrayIndexBy8_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 8);
end;

procedure lpeDynArrayIndexBy8_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 8);
end;

procedure lpeDynArrayIndexBy8_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 8);
end;

procedure lpeDynArrayIndexBy8_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 8);
end;

procedure lpeDynArrayIndexBy8_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 8);
end;

procedure lpeDynArrayIndexBy8_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 8);
end;

// dynarray index by 12
procedure lpeDynArrayIndexBy12_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 12);
end;

procedure lpeDynArrayIndexBy12_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 12);
end;

procedure lpeDynArrayIndexBy12_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 12);
end;

procedure lpeDynArrayIndexBy12_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 12);
end;

procedure lpeDynArrayIndexBy12_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 12);
end;

procedure lpeDynArrayIndexBy12_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 12);
end;

procedure lpeDynArrayIndexBy12_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 12);
end;

procedure lpeDynArrayIndexBy12_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 12);
end;

// dynarray index by 16
procedure lpeDynArrayIndexBy16_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 16);
end;

procedure lpeDynArrayIndexBy16_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 16);
end;

procedure lpeDynArrayIndexBy16_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 16);
end;

procedure lpeDynArrayIndexBy16_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 16);
end;

procedure lpeDynArrayIndexBy16_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 16);
end;

procedure lpeDynArrayIndexBy16_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 16);
end;

procedure lpeDynArrayIndexBy16_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 16);
end;

procedure lpeDynArrayIndexBy16_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 16);
end;

// dynarray index by 24
procedure lpeDynArrayIndexBy24_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 24);
end;

procedure lpeDynArrayIndexBy24_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 24);
end;

procedure lpeDynArrayIndexBy24_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 24);
end;

procedure lpeDynArrayIndexBy24_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 24);
end;

procedure lpeDynArrayIndexBy24_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 24);
end;

procedure lpeDynArrayIndexBy24_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 24);
end;

procedure lpeDynArrayIndexBy24_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 24);
end;

procedure lpeDynArrayIndexBy24_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 24);
end;

// dynarray index by 32
procedure lpeDynArrayIndexBy32_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt8(Right)^ < 0) or (PInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt8(Right)^ * 32);
end;

procedure lpeDynArrayIndexBy32_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt8(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt8(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt8(Right)^ * 32);
end;

procedure lpeDynArrayIndexBy32_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt16(Right)^ < 0) or (PInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt16(Right)^ * 32);
end;

procedure lpeDynArrayIndexBy32_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt16(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt16(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt16(Right)^ * 32);
end;

procedure lpeDynArrayIndexBy32_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt32(Right)^ < 0) or (PInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt32(Right)^ * 32);
end;

procedure lpeDynArrayIndexBy32_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt32(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt32(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt32(Right)^ * 32);
end;

procedure lpeDynArrayIndexBy32_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PInt64(Right)^ < 0) or (PInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PInt64(Right)^ * 32);
end;

procedure lpeDynArrayIndexBy32_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (PPointer(Left)^ = nil) or (PUInt64(Right)^ {$IFDEF DELPHI}>={$ELSE}>{$ENDIF} PSizeInt(PPointer(Left)^)[-1]) then
    if (PPointer(Left)^ <> nil) then
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, PSizeInt(PPointer(Left)^)[-1] {$IFDEF DELPHI}-1{$ENDIF}])
    else
      LapeExceptionFmt(lpeIndexOutOfRange, [PUInt64(Right)^, 0, -1]);
  PPointer(Dest)^ := PByte(PPointer(Left)^) + (PUInt64(Right)^ * 32);
end;

// range check: Dest is Low, Left the index and Right High, the bounds as SizeInt
procedure lpeRangeCheck_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt8(Left)^) < PSizeInt(Dest)^) or (SizeInt(PInt8(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt8(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

procedure lpeRangeCheck_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt8(Left)^) < PSizeInt(Dest)^) or (SizeInt(PUInt8(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt8(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

procedure lpeRangeCheck_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt16(Left)^) < PSizeInt(Dest)^) or (SizeInt(PInt16(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt16(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

procedure lpeRangeCheck_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt16(Left)^) < PSizeInt(Dest)^) or (SizeInt(PUInt16(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt16(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

procedure lpeRangeCheck_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt32(Left)^) < PSizeInt(Dest)^) or (SizeInt(PInt32(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt32(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

procedure lpeRangeCheck_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt32(Left)^) < PSizeInt(Dest)^) or (SizeInt(PUInt32(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt32(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

procedure lpeRangeCheck_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt64(Left)^) < PSizeInt(Dest)^) or (SizeInt(PInt64(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt64(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

procedure lpeRangeCheck_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt64(Left)^) < PSizeInt(Dest)^) or (SizeInt(PUInt64(Left)^) > PSizeInt(Right)^) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt64(Left)^), PSizeInt(Dest)^, PSizeInt(Right)^]);
end;

function getEvalProc_DynArrayRangeCheck(IndexType: ELapeBaseType): TLapeEvalProc;
begin
  case IndexType of
    ltInt8:   Result := @lpeDynArrayRangeCheck_WithInt8;
    ltUInt8:  Result := @lpeDynArrayRangeCheck_WithUInt8;
    ltInt16:  Result := @lpeDynArrayRangeCheck_WithInt16;
    ltUInt16: Result := @lpeDynArrayRangeCheck_WithUInt16;
    ltInt32:  Result := @lpeDynArrayRangeCheck_WithInt32;
    ltUInt32: Result := @lpeDynArrayRangeCheck_WithUInt32;
    ltInt64:  Result := @lpeDynArrayRangeCheck_WithInt64;
    ltUInt64: Result := @lpeDynArrayRangeCheck_WithUInt64;
    else
      LapeException(lpeImpossible);
  end;
end;

function getEvalProc_PointerIndex(Size: Integer; IndexType: ELapeBaseType): TLapeEvalProc;
begin
  Result := nil;

  case Size of
    4:
      case IndexType of
        ltInt8:   Result   := @lpePointerIndexBy4_WithInt8;
        ltUInt8:  Result  := @lpePointerIndexBy4_WithUInt8;
        ltInt16:  Result  := @lpePointerIndexBy4_WithInt16;
        ltUInt16: Result := @lpePointerIndexBy4_WithUInt16;
        ltInt32:  Result  := @lpePointerIndexBy4_WithInt32;
        ltUInt32: Result := @lpePointerIndexBy4_WithUInt32;
        ltInt64:  Result  := @lpePointerIndexBy4_WithInt64;
        ltUInt64: Result := @lpePointerIndexBy4_WithUInt64;
      end;

    8:
      case IndexType of
        ltInt8:   Result   := @lpePointerIndexBy8_WithInt8;
        ltUInt8:  Result  := @lpePointerIndexBy8_WithUInt8;
        ltInt16:  Result  := @lpePointerIndexBy8_WithInt16;
        ltUInt16: Result := @lpePointerIndexBy8_WithUInt16;
        ltInt32:  Result  := @lpePointerIndexBy8_WithInt32;
        ltUInt32: Result := @lpePointerIndexBy8_WithUInt32;
        ltInt64:  Result  := @lpePointerIndexBy8_WithInt64;
        ltUInt64: Result := @lpePointerIndexBy8_WithUInt64;
      end;

    16:
      case IndexType of
        ltInt8:   Result   := @lpePointerIndexBy16_WithInt8;
        ltUInt8:  Result  := @lpePointerIndexBy16_WithUInt8;
        ltInt16:  Result  := @lpePointerIndexBy16_WithInt16;
        ltUInt16: Result := @lpePointerIndexBy16_WithUInt16;
        ltInt32:  Result  := @lpePointerIndexBy16_WithInt32;
        ltUInt32: Result := @lpePointerIndexBy16_WithUInt32;
        ltInt64:  Result  := @lpePointerIndexBy16_WithInt64;
        ltUInt64: Result := @lpePointerIndexBy16_WithUInt64;
      end;

    24:
      case IndexType of
        ltInt8:   Result   := @lpePointerIndexBy24_WithInt8;
        ltUInt8:  Result  := @lpePointerIndexBy24_WithUInt8;
        ltInt16:  Result  := @lpePointerIndexBy24_WithInt16;
        ltUInt16: Result := @lpePointerIndexBy24_WithUInt16;
        ltInt32:  Result  := @lpePointerIndexBy24_WithInt32;
        ltUInt32: Result := @lpePointerIndexBy24_WithUInt32;
        ltInt64:  Result  := @lpePointerIndexBy24_WithInt64;
        ltUInt64: Result := @lpePointerIndexBy24_WithUInt64;
      end;

    32:
      case IndexType of
        ltInt8:   Result   := @lpePointerIndexBy32_WithInt8;
        ltUInt8:  Result  := @lpePointerIndexBy32_WithUInt8;
        ltInt16:  Result  := @lpePointerIndexBy32_WithInt16;
        ltUInt16: Result := @lpePointerIndexBy32_WithUInt16;
        ltInt32:  Result  := @lpePointerIndexBy32_WithInt32;
        ltUInt32: Result := @lpePointerIndexBy32_WithUInt32;
        ltInt64:  Result  := @lpePointerIndexBy32_WithInt64;
        ltUInt64: Result := @lpePointerIndexBy32_WithUInt64;
      end;
  end;

  if ({$IFNDEF FPC}@{$ENDIF}Result = nil) then
    LapeException(lpeImpossible);
end;


function getEvalProc_Inc(Size: Integer; CountType: ELapeBaseType): TLapeEvalProc;
begin
  Result := nil;

  case Size of
    1:
      case CountType of
        ltInt8:    Result := @lpeIncSize1_WithInt8;
        ltUInt8:   Result := @lpeIncSize1_WithUInt8;
        ltInt16:   Result := @lpeIncSize1_WithInt16;
        ltUInt16:  Result := @lpeIncSize1_WithUInt16;
        ltInt32:   Result := @lpeIncSize1_WithInt32;
        ltUInt32:  Result := @lpeIncSize1_WithUInt32;
        ltInt64:   Result := @lpeIncSize1_WithInt64;
        ltUInt64:  Result := @lpeIncSize1_WithUInt64;
      end;

    2:
      case CountType of
        ltInt8:    Result := @lpeIncSize2_WithInt8;
        ltUInt8:   Result := @lpeIncSize2_WithUInt8;
        ltInt16:   Result := @lpeIncSize2_WithInt16;
        ltUInt16:  Result := @lpeIncSize2_WithUInt16;
        ltInt32:   Result := @lpeIncSize2_WithInt32;
        ltUInt32:  Result := @lpeIncSize2_WithUInt32;
        ltInt64:   Result := @lpeIncSize2_WithInt64;
        ltUInt64:  Result := @lpeIncSize2_WithUInt64;
      end;

    4:
      case CountType of
        ltInt8:    Result := @lpeIncSize4_WithInt8;
        ltUInt8:   Result := @lpeIncSize4_WithUInt8;
        ltInt16:   Result := @lpeIncSize4_WithInt16;
        ltUInt16:  Result := @lpeIncSize4_WithUInt16;
        ltInt32:   Result := @lpeIncSize4_WithInt32;
        ltUInt32:  Result := @lpeIncSize4_WithUInt32;
        ltInt64:   Result := @lpeIncSize4_WithInt64;
        ltUInt64:  Result := @lpeIncSize4_WithUInt64;
      end;

    8:
      case CountType of
        ltInt8:    Result := @lpeIncSize8_WithInt8;
        ltUInt8:   Result := @lpeIncSize8_WithUInt8;
        ltInt16:   Result := @lpeIncSize8_WithInt16;
        ltUInt16:  Result := @lpeIncSize8_WithUInt16;
        ltInt32:   Result := @lpeIncSize8_WithInt32;
        ltUInt32:  Result := @lpeIncSize8_WithUInt32;
        ltInt64:   Result := @lpeIncSize8_WithInt64;
        ltUInt64:  Result := @lpeIncSize8_WithUInt64;
      end;
  end;

  if ({$IFNDEF FPC}@{$ENDIF}Result = nil) then
    LapeException(lpeImpossible);
end;

function getEvalProc_Dec(Size: Integer; CountType: ELapeBaseType): TLapeEvalProc;
begin
  Result := nil;

  case Size of
    1:
      case CountType of
        ltInt8:    Result := @lpeDecSize1_WithInt8;
        ltUInt8:   Result := @lpeDecSize1_WithUInt8;
        ltInt16:   Result := @lpeDecSize1_WithInt16;
        ltUInt16:  Result := @lpeDecSize1_WithUInt16;
        ltInt32:   Result := @lpeDecSize1_WithInt32;
        ltUInt32:  Result := @lpeDecSize1_WithUInt32;
        ltInt64:   Result := @lpeDecSize1_WithInt64;
        ltUInt64:  Result := @lpeDecSize1_WithUInt64;
      end;

    2:
      case CountType of
        ltInt8:    Result := @lpeDecSize2_WithInt8;
        ltUInt8:   Result := @lpeDecSize2_WithUInt8;
        ltInt16:   Result := @lpeDecSize2_WithInt16;
        ltUInt16:  Result := @lpeDecSize2_WithUInt16;
        ltInt32:   Result := @lpeDecSize2_WithInt32;
        ltUInt32:  Result := @lpeDecSize2_WithUInt32;
        ltInt64:   Result := @lpeDecSize2_WithInt64;
        ltUInt64:  Result := @lpeDecSize2_WithUInt64;
      end;

    4:
      case CountType of
        ltInt8:    Result := @lpeDecSize4_WithInt8;
        ltUInt8:   Result := @lpeDecSize4_WithUInt8;
        ltInt16:   Result := @lpeDecSize4_WithInt16;
        ltUInt16:  Result := @lpeDecSize4_WithUInt16;
        ltInt32:   Result := @lpeDecSize4_WithInt32;
        ltUInt32:  Result := @lpeDecSize4_WithUInt32;
        ltInt64:   Result := @lpeDecSize4_WithInt64;
        ltUInt64:  Result := @lpeDecSize4_WithUInt64;
      end;

    8:
      case CountType of
        ltInt8:    Result := @lpeDecSize8_WithInt8;
        ltUInt8:   Result := @lpeDecSize8_WithUInt8;
        ltInt16:   Result := @lpeDecSize8_WithInt16;
        ltUInt16:  Result := @lpeDecSize8_WithUInt16;
        ltInt32:   Result := @lpeDecSize8_WithInt32;
        ltUInt32:  Result := @lpeDecSize8_WithUInt32;
        ltInt64:   Result := @lpeDecSize8_WithInt64;
        ltUInt64:  Result := @lpeDecSize8_WithUInt64;
      end;
  end;

  if ({$IFNDEF FPC}@{$ENDIF}Result = nil) then
    LapeException(lpeImpossible);
end;


// string index: Left is the string and Right the index, the Unique ones make the string unique first.
// A WideString is never shared, so it has no Unique ones.

procedure lpeAnsiStringIndex_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt8(Right)^) < 1) or (SizeInt(PInt8(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt8(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt8(Right)^) - 1);
end;

procedure lpeAnsiStringIndex_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt8(Right)^) < 1) or (SizeInt(PUInt8(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt8(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt8(Right)^) - 1);
end;

procedure lpeAnsiStringIndex_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt16(Right)^) < 1) or (SizeInt(PInt16(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt16(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt16(Right)^) - 1);
end;

procedure lpeAnsiStringIndex_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt16(Right)^) < 1) or (SizeInt(PUInt16(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt16(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt16(Right)^) - 1);
end;

procedure lpeAnsiStringIndex_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt32(Right)^) < 1) or (SizeInt(PInt32(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt32(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt32(Right)^) - 1);
end;

procedure lpeAnsiStringIndex_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt32(Right)^) < 1) or (SizeInt(PUInt32(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt32(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt32(Right)^) - 1);
end;

procedure lpeAnsiStringIndex_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt64(Right)^) < 1) or (SizeInt(PInt64(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt64(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt64(Right)^) - 1);
end;

procedure lpeAnsiStringIndex_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt64(Right)^) < 1) or (SizeInt(PUInt64(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt64(Right)^), 1, Length(PAnsiString(Left)^)]);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt64(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt8(Right)^) < 1) or (SizeInt(PInt8(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt8(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt8(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt8(Right)^) < 1) or (SizeInt(PUInt8(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt8(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt8(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt16(Right)^) < 1) or (SizeInt(PInt16(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt16(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt16(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt16(Right)^) < 1) or (SizeInt(PUInt16(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt16(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt16(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt32(Right)^) < 1) or (SizeInt(PInt32(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt32(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt32(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt32(Right)^) < 1) or (SizeInt(PUInt32(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt32(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt32(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt64(Right)^) < 1) or (SizeInt(PInt64(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt64(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PInt64(Right)^) - 1);
end;

procedure lpeAnsiStringUniqueIndex_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt64(Right)^) < 1) or (SizeInt(PUInt64(Right)^) > Length(PAnsiString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt64(Right)^), 1, Length(PAnsiString(Left)^)]);
  UniqueString(PAnsiString(Left)^);
  PPointer(Dest)^ := PAnsiChar(PPointer(Left)^) + (SizeInt(PUInt64(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt8(Right)^) < 1) or (SizeInt(PInt8(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt8(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt8(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt8(Right)^) < 1) or (SizeInt(PUInt8(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt8(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt8(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt16(Right)^) < 1) or (SizeInt(PInt16(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt16(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt16(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt16(Right)^) < 1) or (SizeInt(PUInt16(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt16(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt16(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt32(Right)^) < 1) or (SizeInt(PInt32(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt32(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt32(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt32(Right)^) < 1) or (SizeInt(PUInt32(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt32(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt32(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt64(Right)^) < 1) or (SizeInt(PInt64(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt64(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt64(Right)^) - 1);
end;

procedure lpeUnicodeStringIndex_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt64(Right)^) < 1) or (SizeInt(PUInt64(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt64(Right)^), 1, Length(PUnicodeString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt64(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt8(Right)^) < 1) or (SizeInt(PInt8(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt8(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt8(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt8(Right)^) < 1) or (SizeInt(PUInt8(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt8(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt8(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt16(Right)^) < 1) or (SizeInt(PInt16(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt16(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt16(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt16(Right)^) < 1) or (SizeInt(PUInt16(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt16(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt16(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt32(Right)^) < 1) or (SizeInt(PInt32(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt32(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt32(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt32(Right)^) < 1) or (SizeInt(PUInt32(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt32(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt32(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt64(Right)^) < 1) or (SizeInt(PInt64(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt64(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt64(Right)^) - 1);
end;

procedure lpeUnicodeStringUniqueIndex_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt64(Right)^) < 1) or (SizeInt(PUInt64(Right)^) > Length(PUnicodeString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt64(Right)^), 1, Length(PUnicodeString(Left)^)]);
  UniqueString(PUnicodeString(Left)^);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt64(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt8(Right)^) < 1) or (SizeInt(PInt8(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt8(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt8(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithUInt8(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt8(Right)^) < 1) or (SizeInt(PUInt8(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt8(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt8(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt16(Right)^) < 1) or (SizeInt(PInt16(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt16(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt16(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithUInt16(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt16(Right)^) < 1) or (SizeInt(PUInt16(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt16(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt16(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt32(Right)^) < 1) or (SizeInt(PInt32(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt32(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt32(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithUInt32(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt32(Right)^) < 1) or (SizeInt(PUInt32(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt32(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt32(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PInt64(Right)^) < 1) or (SizeInt(PInt64(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PInt64(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PInt64(Right)^) - 1);
end;

procedure lpeWideStringIndex_WithUInt64(const Dest, Left, Right: Pointer); {$IFDEF Lape_CDECL}cdecl;{$ENDIF}
begin
  if (SizeInt(PUInt64(Right)^) < 1) or (SizeInt(PUInt64(Right)^) > Length(PWideString(Left)^)) then
    LapeExceptionFmt(lpeIndexOutOfRange, [SizeInt(PUInt64(Right)^), 1, Length(PWideString(Left)^)]);
  PPointer(Dest)^ := PWideChar(PPointer(Left)^) + (SizeInt(PUInt64(Right)^) - 1);
end;

function getEvalProc_DynArrayIndex(Size: Integer; IndexType: ELapeBaseType): TLapeEvalProc;
begin
  Result := nil;

  case Size of
    1:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy1_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy1_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy1_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy1_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy1_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy1_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy1_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy1_WithUInt64;
      end;

    2:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy2_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy2_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy2_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy2_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy2_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy2_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy2_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy2_WithUInt64;
      end;

    4:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy4_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy4_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy4_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy4_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy4_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy4_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy4_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy4_WithUInt64;
      end;

    8:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy8_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy8_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy8_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy8_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy8_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy8_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy8_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy8_WithUInt64;
      end;

    12:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy12_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy12_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy12_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy12_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy12_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy12_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy12_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy12_WithUInt64;
      end;

    16:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy16_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy16_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy16_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy16_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy16_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy16_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy16_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy16_WithUInt64;
      end;

    24:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy24_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy24_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy24_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy24_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy24_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy24_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy24_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy24_WithUInt64;
      end;

    32:
      case IndexType of
        ltInt8:    Result := @lpeDynArrayIndexBy32_WithInt8;
        ltUInt8:   Result := @lpeDynArrayIndexBy32_WithUInt8;
        ltInt16:   Result := @lpeDynArrayIndexBy32_WithInt16;
        ltUInt16:  Result := @lpeDynArrayIndexBy32_WithUInt16;
        ltInt32:   Result := @lpeDynArrayIndexBy32_WithInt32;
        ltUInt32:  Result := @lpeDynArrayIndexBy32_WithUInt32;
        ltInt64:   Result := @lpeDynArrayIndexBy32_WithInt64;
        ltUInt64:  Result := @lpeDynArrayIndexBy32_WithUInt64;
      end;
  end;

  if ({$IFNDEF FPC}@{$ENDIF}Result = nil) then
    LapeException(lpeImpossible);
end;


function getEvalProc_RangeCheck(IndexType: ELapeBaseType): TLapeEvalProc;
begin
  case IndexType of
    ltInt8:    Result := @lpeRangeCheck_WithInt8;
    ltUInt8:   Result := @lpeRangeCheck_WithUInt8;
    ltInt16:   Result := @lpeRangeCheck_WithInt16;
    ltUInt16:  Result := @lpeRangeCheck_WithUInt16;
    ltInt32:   Result := @lpeRangeCheck_WithInt32;
    ltUInt32:  Result := @lpeRangeCheck_WithUInt32;
    ltInt64:   Result := @lpeRangeCheck_WithInt64;
    ltUInt64:  Result := @lpeRangeCheck_WithUInt64;
    else
      LapeException(lpeImpossible);
  end;
end;

function getEvalProc_StringIndex(StringType: ELapeBaseType; Unique: Boolean; IndexType: ELapeBaseType): TLapeEvalProc;
begin
  Result := nil;

  {$IFDEF FPC_WIDESTRING_EQUAL_UNICODESTRING}
  if (StringType = ltWideString) then
    StringType := ltUnicodeString;
  {$ENDIF}

  case StringType of
    ltAnsiString:
      if Unique then
        case IndexType of
          ltInt8:    Result := @lpeAnsiStringUniqueIndex_WithInt8;
          ltUInt8:   Result := @lpeAnsiStringUniqueIndex_WithUInt8;
          ltInt16:   Result := @lpeAnsiStringUniqueIndex_WithInt16;
          ltUInt16:  Result := @lpeAnsiStringUniqueIndex_WithUInt16;
          ltInt32:   Result := @lpeAnsiStringUniqueIndex_WithInt32;
          ltUInt32:  Result := @lpeAnsiStringUniqueIndex_WithUInt32;
          ltInt64:   Result := @lpeAnsiStringUniqueIndex_WithInt64;
          ltUInt64:  Result := @lpeAnsiStringUniqueIndex_WithUInt64;
        end
      else
        case IndexType of
          ltInt8:    Result := @lpeAnsiStringIndex_WithInt8;
          ltUInt8:   Result := @lpeAnsiStringIndex_WithUInt8;
          ltInt16:   Result := @lpeAnsiStringIndex_WithInt16;
          ltUInt16:  Result := @lpeAnsiStringIndex_WithUInt16;
          ltInt32:   Result := @lpeAnsiStringIndex_WithInt32;
          ltUInt32:  Result := @lpeAnsiStringIndex_WithUInt32;
          ltInt64:   Result := @lpeAnsiStringIndex_WithInt64;
          ltUInt64:  Result := @lpeAnsiStringIndex_WithUInt64;
        end;
    ltUnicodeString:
      if Unique then
        case IndexType of
          ltInt8:    Result := @lpeUnicodeStringUniqueIndex_WithInt8;
          ltUInt8:   Result := @lpeUnicodeStringUniqueIndex_WithUInt8;
          ltInt16:   Result := @lpeUnicodeStringUniqueIndex_WithInt16;
          ltUInt16:  Result := @lpeUnicodeStringUniqueIndex_WithUInt16;
          ltInt32:   Result := @lpeUnicodeStringUniqueIndex_WithInt32;
          ltUInt32:  Result := @lpeUnicodeStringUniqueIndex_WithUInt32;
          ltInt64:   Result := @lpeUnicodeStringUniqueIndex_WithInt64;
          ltUInt64:  Result := @lpeUnicodeStringUniqueIndex_WithUInt64;
        end
      else
        case IndexType of
          ltInt8:    Result := @lpeUnicodeStringIndex_WithInt8;
          ltUInt8:   Result := @lpeUnicodeStringIndex_WithUInt8;
          ltInt16:   Result := @lpeUnicodeStringIndex_WithInt16;
          ltUInt16:  Result := @lpeUnicodeStringIndex_WithUInt16;
          ltInt32:   Result := @lpeUnicodeStringIndex_WithInt32;
          ltUInt32:  Result := @lpeUnicodeStringIndex_WithUInt32;
          ltInt64:   Result := @lpeUnicodeStringIndex_WithInt64;
          ltUInt64:  Result := @lpeUnicodeStringIndex_WithUInt64;
        end;
    ltWideString:
      case IndexType of
        ltInt8:    Result := @lpeWideStringIndex_WithInt8;
        ltUInt8:   Result := @lpeWideStringIndex_WithUInt8;
        ltInt16:   Result := @lpeWideStringIndex_WithInt16;
        ltUInt16:  Result := @lpeWideStringIndex_WithUInt16;
        ltInt32:   Result := @lpeWideStringIndex_WithInt32;
        ltUInt32:  Result := @lpeWideStringIndex_WithUInt32;
        ltInt64:   Result := @lpeWideStringIndex_WithInt64;
        ltUInt64:  Result := @lpeWideStringIndex_WithUInt64;
      end;
  end;
  if (Result = nil) then
    LapeException(lpeImpossible);
end;

end.

// SPDX-License-Identifier: LGPL-3.0-linking-exception

{ @abstract(Search for libraries on MacOS.)

  This unit allows to find the latest implementation of a library.
  Note that between different versions, there may be incompatibilities
  (in the signature of the functions or the record types). So make sure
  the functions you are calling are stable or check the version of the
  library once its loaded using one of its functions.
}
unit darwinlib;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

function FindDarwinLibrary(AName: string; AMinimumVersion: integer = 0): string;

implementation

function FindDarwinLibrary(AName: string; AMinimumVersion: integer): string;
const
  // Homebrew uses /opt/homebrew on Apple Silicon and /usr/local on Intel,
  // MacPorts uses /opt/local
  BinPaths: array[1..{$IFDEF CPUAARCH64}4{$ELSE}3{$ENDIF}] of string =
    ({$IFDEF CPUAARCH64}'/opt/homebrew/lib', {$ENDIF}'/usr/local/lib',
     '/opt/local/lib', '/usr/lib');
var
  i, comparison: integer;
  searchRec: TRawByteSearchRec;
  path, candidate, version, bestVersion: string;

  { Split the entire numeric suffix, keeping dots in the library name. }
  function SplitVersion(var ABase: string): string;
  var
    p, last: integer;
  begin
    last := length(ABase);
    p := last;
    while (p > 0) and (ABase[p] in ['0'..'9']) do
    begin
      while (p > 0) and (ABase[p] in ['0'..'9']) do dec(p);
      if (p = 0) or (ABase[p] <> '.') then break;
      last := p-1;
      dec(p);
    end;
    result := copy(ABase, last+2);
    SetLength(ABase, last);
  end;

  { Compare decimal components by significant length, then by digits. }
  function NextPart(var AVersion: string): string;
  var
    p, first: integer;
  begin
    p := pos('.', AVersion);
    if p = 0 then p := length(AVersion)+1;
    first := 1;
    while (first < p-1) and (AVersion[first] = '0') do inc(first);
    result := copy(AVersion, first, p-first);
    delete(AVersion, 1, p);
  end;

  function CompareVersions(A, B: string): integer;
  var
    partA, partB: string;
  begin
    while (A <> '') and (B <> '') do
    begin
      partA := NextPart(A);
      partB := NextPart(B);
      result := length(partA) - length(partB);
      if result <> 0 then exit;
      result := CompareStr(partA, partB);
      if result <> 0 then exit;
    end;
    result := length(A) - length(B);
  end;

begin
  if ExtractFileExt(AName) = '.dylib' then AName := ChangeFileExt(AName, '');
  bestVersion := SplitVersion(AName);
  if AMinimumVersion > 0 then bestVersion := IntToStr(AMinimumVersion);
  result := '';
  for i := 0 to high(BinPaths) do
  begin
    if i = 0 then
    begin
      path := GetUserDir;
      if path = '' then continue;
      path := IncludeTrailingPathDelimiter(path) + 'lib';
    end else
      path := BinPaths[i];
    path := IncludeTrailingPathDelimiter(path);
    if FindFirst(path+AName+'.*.dylib', faAnyFile, searchRec) <> 0 then continue;
    repeat
      if (searchRec.Attr and faDirectory) <> 0 then continue;
      candidate := ChangeFileExt(searchRec.Name, '');
      version := SplitVersion(candidate);
      if (candidate <> AName) or (version = '') then continue;
      comparison := CompareVersions(version, bestVersion);
      if (comparison > 0) or ((comparison = 0) and (result = '')) then
      begin
        result := path+searchRec.Name;
        bestVersion := version;
      end;
    until FindNext(searchRec) <> 0;
    FindClose(searchRec);
  end;
end;

end.


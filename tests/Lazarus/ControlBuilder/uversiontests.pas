unit UVersionTests;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, OPCB;

type

  { TVersionTests }

  TVersionTests = class(TTestCase)
  private
    function LpkVersionPart(const ALpk, APart: string): Integer;
  published
    procedure TestVersionStringMatchesNumbers;
    procedure TestVersionMatchesLazarusPackage;
  end;

implementation

const
  LpkRelativePath = '..' + PathDelim + '..' + PathDelim + '..' + PathDelim +
    'packages' + PathDelim + 'opcb_pkg.lpk';

{ TVersionTests }

function TVersionTests.LpkVersionPart(const ALpk, APart: string): Integer;
var
  Tag, Attr: string;
  P, Q: Integer;
begin
  // The package's own <Version Major=".." Minor=".." Release=".."/> is the
  // one after <License>: the <Version Value=".."/> tags before and after it
  // are format versions. Lazarus leaves out a part that is 0.
  P := Pos('<License ', ALpk);
  AssertTrue('No <License> in opcb_pkg.lpk', P > 0);
  Tag := Copy(ALpk, P, MaxInt);
  P := Pos('<Version ', Tag);
  AssertTrue('No <Version> after <License> in opcb_pkg.lpk', P > 0);
  Tag := Copy(Tag, P, MaxInt);
  Tag := Copy(Tag, 1, Pos('/>', Tag));

  Attr := APart + '="';
  P := Pos(Attr, Tag);
  if P = 0 then
    Exit(0);
  Inc(P, Length(Attr));
  Q := P;
  while (Q <= Length(Tag)) and (Tag[Q] <> '"') do
    Inc(Q);
  Result := StrToInt(Copy(Tag, P, Q - P));
end;

procedure TVersionTests.TestVersionStringMatchesNumbers;
begin
  AssertEquals(
    Format('%d.%d.%d', [OPCB_VERSION_MAJOR, OPCB_VERSION_MINOR, OPCB_VERSION_PATCH]),
    OPCB_VERSION);
end;

procedure TVersionTests.TestVersionMatchesLazarusPackage;
var
  Lpk: TStringList;
  FileName: string;
begin
  FileName := ExtractFilePath(ParamStr(0)) + LpkRelativePath;
  AssertTrue('Not found: ' + FileName, FileExists(FileName));
  Lpk := TStringList.Create;
  try
    Lpk.LoadFromFile(FileName);
    AssertEquals('Major', OPCB_VERSION_MAJOR, LpkVersionPart(Lpk.Text, 'Major'));
    AssertEquals('Minor', OPCB_VERSION_MINOR, LpkVersionPart(Lpk.Text, 'Minor'));
    AssertEquals('Release (patch)', OPCB_VERSION_PATCH, LpkVersionPart(Lpk.Text, 'Release'));
  finally
    Lpk.Free;
  end;
end;

initialization
  RegisterTest(TVersionTests);

end.

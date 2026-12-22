unit UVersionTests;

interface

uses
  DUnitX.TestFramework, System.SysUtils, System.Classes, System.IOUtils, OPCB;

type
  [TestFixture]
  TVersionTests = class
  private
    function LpkVersionPart(const ALpk, APart: string): Integer;
  public
    [Test] procedure TestVersionStringMatchesNumbers;
    [Test] procedure TestVersionMatchesLazarusPackage;
  end;

implementation

const
  // The exe runs from tests\Delphi\VCL\Win32\Debug.
  LpkRelativePath = '..\..\..\..\..\packages\opcb_pkg.lpk';

function TVersionTests.LpkVersionPart(const ALpk, APart: string): Integer;
var
  Tag, Attr: string;
  P, Q: Integer;
begin
  // The package's own <Version Major=".." Minor=".." Release=".."/> is the
  // one after <License>: the <Version Value=".."/> tags before and after it
  // are format versions. Lazarus leaves out a part that is 0.
  P := Pos('<License ', ALpk);
  Assert.IsTrue(P > 0, 'No <License> in opcb_pkg.lpk');
  Tag := Copy(ALpk, P, MaxInt);
  P := Pos('<Version ', Tag);
  Assert.IsTrue(P > 0, 'No <Version> after <License> in opcb_pkg.lpk');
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
  Assert.AreEqual(
    Format('%d.%d.%d', [OPCB_VERSION_MAJOR, OPCB_VERSION_MINOR, OPCB_VERSION_PATCH]),
    OPCB_VERSION);
end;

procedure TVersionTests.TestVersionMatchesLazarusPackage;
var
  FileName, Lpk: string;
begin
  FileName := TPath.GetFullPath(ExtractFilePath(ParamStr(0)) + LpkRelativePath);
  Assert.IsTrue(FileExists(FileName), 'Not found: ' + FileName);
  Lpk := TFile.ReadAllText(FileName);
  Assert.AreEqual(OPCB_VERSION_MAJOR, LpkVersionPart(Lpk, 'Major'), 'Major');
  Assert.AreEqual(OPCB_VERSION_MINOR, LpkVersionPart(Lpk, 'Minor'), 'Minor');
  Assert.AreEqual(OPCB_VERSION_PATCH, LpkVersionPart(Lpk, 'Release'), 'Release (patch)');
end;

initialization
  TDUnitX.RegisterTestFixture(TVersionTests);

end.

unit tchelpfileversion;

{$mode objfpc}{$H+}

{ Tests for the supported INF/HLP file format versions. }

interface

uses
  Classes,
  SysUtils,
  fpcunit,
  testregistry,
  IPFFileFormatUnit;

type
  TTestHelpFileVersion = class(TTestCase)
  published
    procedure TestSupportedVersions;
    procedure TestUnsupportedVersions;
  end;

implementation

procedure TTestHelpFileVersion.TestSupportedVersions;
begin
  AssertTrue('Version 2.0 is supported', IsSupportedHelpFileVersion(2, 0));
  AssertTrue('Version 2.1 is supported', IsSupportedHelpFileVersion(2, 1));
  AssertTrue('Version 2.2 is supported', IsSupportedHelpFileVersion(2, 2));
end;

procedure TTestHelpFileVersion.TestUnsupportedVersions;
begin
  AssertFalse('Version 0.0 is not supported', IsSupportedHelpFileVersion(0, 0));
  AssertFalse('Version 1.0 is not supported', IsSupportedHelpFileVersion(1, 0));
  AssertFalse('Version 1.2 is not supported', IsSupportedHelpFileVersion(1, 2));
  AssertFalse('Version 2.3 is not supported', IsSupportedHelpFileVersion(2, 3));
  AssertFalse('Version 2.255 is not supported', IsSupportedHelpFileVersion(2, 255));
  AssertFalse('Version 3.0 is not supported', IsSupportedHelpFileVersion(3, 0));
end;

initialization
  RegisterTest(TTestHelpFileVersion);

end.

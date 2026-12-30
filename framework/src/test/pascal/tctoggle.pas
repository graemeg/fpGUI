unit tctoggle;

{$mode objfpc}{$H+}

{ Regression tests for the animation of TfpgToggle.

  The animation stopped when two paints in a row showed the same slider
  position. A repaint of the window for any other reason stopped it too, and
  the slider stayed half way. }

interface

uses
  fpcunit, testregistry,
  fpg_base, fpg_form, fpg_toggle;

type
  TTestToggleAnimation = class(TTestCase)
  private
    FForm: TfpgForm;
    FToggle: TfpgToggle;
    procedure Wait(const ARepaint: Boolean);
    function  SliderIsAtChecked: Boolean;
    function  SliderIsAtUnChecked: Boolean;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestReachesChecked;
    procedure TestReachesCheckedWhileRepainting;
    procedure TestReachesUnCheckedWhileRepainting;
  end;

implementation

uses
  SysUtils, fpg_main;

type
  { grants test access to the canvas and the paint handler }
  TToggleAccess = class(TfpgToggle);

procedure TTestToggleAnimation.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FForm := TfpgForm.Create(nil);
  FForm.SetPosition(0, 0, 200, 100);
  FToggle := TfpgToggle.Create(FForm);
  FToggle.SetPosition(10, 10, 150, 24);
  FToggle.CheckedColor := TfpgColor($FF0000);
  FToggle.UnCheckedColor := TfpgColor($0000FF);
  FForm.Show;
  fpgApplication.ProcessMessages;
end;

procedure TTestToggleAnimation.TearDown;
begin
  FForm.Free;
  fpgApplication.ProcessMessages;
end;

{ much longer than the animation takes }
procedure TTestToggleAnimation.Wait(const ARepaint: Boolean);
var
  t: QWord;
begin
  t := GetTickCount64 + 600;
  while GetTickCount64 < t do
  begin
    if ARepaint then
      FForm.Invalidate;
    fpgApplication.ProcessMessages;
    Sleep(2);
  end;
end;

{ The colors on both sides of the slider show where it is. The slider moves
  over ToggleWidth - (ToggleWidth - 10) - 2 = 8 pixels. }
function TTestToggleAnimation.SliderIsAtChecked: Boolean;
var
  x: integer;
begin
  x := FToggle.Width - FToggle.ToggleWidth;
  Result := TToggleAccess(FToggle).Canvas.Pixels[x + 8, 12] = FToggle.CheckedColor;
end;

function TTestToggleAnimation.SliderIsAtUnChecked: Boolean;
var
  x: integer;
begin
  x := FToggle.Width - FToggle.ToggleWidth;
  Result := TToggleAccess(FToggle).Canvas.Pixels[x + 1, 12] <> FToggle.CheckedColor;
end;

procedure TTestToggleAnimation.TestReachesChecked;
begin
  FToggle.Checked := True;
  Wait(False);
  AssertTrue(SliderIsAtChecked);
end;

procedure TTestToggleAnimation.TestReachesCheckedWhileRepainting;
begin
  FToggle.Checked := True;
  Wait(True);
  AssertTrue(SliderIsAtChecked);
end;

procedure TTestToggleAnimation.TestReachesUnCheckedWhileRepainting;
begin
  FToggle.UseAnimation := False;
  FToggle.Checked := True;
  Wait(False);
  AssertTrue('start', SliderIsAtChecked);
  FToggle.UseAnimation := True;
  FToggle.Checked := False;
  Wait(True);
  AssertTrue(SliderIsAtUnChecked);
end;

initialization
  RegisterTest(TTestToggleAnimation);

end.

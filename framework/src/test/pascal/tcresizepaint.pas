unit tcresizepaint;

{$mode objfpc}{$h+}

interface

uses
  Classes,
  SysUtils,
  fpcunit, testutils, testregistry,
  fpg_base,
  fpg_main,
  fpg_form,
  fpg_button;

type

  { A program that changes the size of a form or a widget must get a new picture
    of it, whether it became smaller or larger. }

  TTestResizePaint = class(TTestCase)
  private
    FForm: TfpgForm;
    FButton: TfpgButton;
    procedure CheckPaintQueued(AExpected: Boolean);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFormGrows;
    procedure TestFormShrinks;
    procedure TestWidgetGrows;
    procedure TestWidgetShrinks;
    procedure TestSameSizeNeedsNoPaint;
  end;


procedure RegisterTests;


implementation

type
  TFormFriend = class(TfpgForm);


procedure RegisterTests;
begin
  RegisterTest(TTestResizePaint);
end;


{ TTestResizePaint }

procedure TTestResizePaint.SetUp;
begin
  inherited SetUp;
  FForm := TfpgForm.Create(nil);
  FForm.Width := 200;
  FForm.Height := 100;
  FButton := TfpgButton.Create(FForm);
  FButton.Left := 10;
  FButton.Top := 10;
  FButton.Width := 80;
  FButton.Height := 24;
  FForm.UpdatePosition;
  FButton.UpdatePosition;
  { The window is not shown, so there are no events from the platform }
  TFormFriend(FForm).DoAllocateWindowHandle;
  fpgDeleteMessagesForTarget(FForm);
end;

procedure TTestResizePaint.TearDown;
begin
  fpgDeleteMessagesForTarget(FForm);
  FreeAndNil(FForm);
  inherited TearDown;
end;

procedure TTestResizePaint.CheckPaintQueued(AExpected: Boolean);
begin
  AssertEquals('Paint is queued', AExpected, fpgPeekMessage(FForm, FPGM_PAINT));
end;

procedure TTestResizePaint.TestFormGrows;
begin
  FForm.Width := 260;
  FForm.UpdatePosition;
  CheckPaintQueued(True);
end;

procedure TTestResizePaint.TestFormShrinks;
begin
  FForm.Width := 150;
  FForm.UpdatePosition;
  CheckPaintQueued(True);
end;

procedure TTestResizePaint.TestWidgetGrows;
begin
  FButton.Width := 120;
  FButton.UpdatePosition;
  CheckPaintQueued(True);
end;

procedure TTestResizePaint.TestWidgetShrinks;
begin
  FButton.Width := 40;
  FButton.UpdatePosition;
  CheckPaintQueued(True);
end;

procedure TTestResizePaint.TestSameSizeNeedsNoPaint;
begin
  FForm.UpdatePosition;
  FButton.UpdatePosition;
  CheckPaintQueued(False);
end;


initialization
  RegisterTests;

end.

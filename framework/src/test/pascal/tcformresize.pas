unit tcformresize;

{$mode objfpc}{$h+}

interface

uses
  Classes,
  SysUtils,
  fpcunit, testutils, testregistry,
  fpg_base,
  fpg_main,
  fpg_form;

type

  { TTestFormResize }

  TTestFormResize = class(TTestCase)
  private
    FForm: TfpgForm;
    procedure ResizeByWindowManager(AWidth, AHeight: TfpgCoord);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { The window manager only continues an interactive resize after a new frame,
      so every size must be followed by a paint, also without any widgets that
      are anchored or aligned. }
    procedure TestResizeIsFollowedByPaint;
  end;


procedure RegisterTests;


implementation

type
  TFormFriend = class(TfpgForm);


procedure RegisterTests;
begin
  RegisterTest(TTestFormResize);
end;


{ TTestFormResize }

procedure TTestFormResize.SetUp;
begin
  inherited SetUp;
  FForm := TfpgForm.Create(nil);
  FForm.Width := 200;
  FForm.Height := 100;
  FForm.UpdatePosition;
  { The window is not shown, so there are no events from the platform }
  TFormFriend(FForm).DoAllocateWindowHandle;
  fpgDeleteMessagesForTarget(FForm);
end;

procedure TTestFormResize.TearDown;
begin
  fpgDeleteMessagesForTarget(FForm);
  FreeAndNil(FForm);
  inherited TearDown;
end;

procedure TTestFormResize.ResizeByWindowManager(AWidth, AHeight: TfpgCoord);
var
  params: TfpgMessageParams;
begin
  FillChar(params, SizeOf(params), 0);
  params.rect.SetRect(0, 0, AWidth, AHeight);
  fpgSendMessage(nil, FForm, FPGM_RESIZE, params);
end;

procedure TTestFormResize.TestResizeIsFollowedByPaint;
begin
  AssertFalse('Precondition: no paint queued', fpgPeekMessage(FForm, FPGM_PAINT));

  ResizeByWindowManager(260, 140);

  AssertEquals('Width', 260, FForm.ActualWidth);
  AssertEquals('Height', 140, FForm.ActualHeight);
  AssertTrue('A paint must be queued', fpgPeekMessage(FForm, FPGM_PAINT));
end;


initialization
  RegisterTests;

end.

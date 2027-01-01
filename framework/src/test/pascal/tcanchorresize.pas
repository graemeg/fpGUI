unit tcanchorresize;

{$mode objfpc}{$h+}

interface

uses
  Classes,
  SysUtils,
  fpcunit, testutils, testregistry,
  fpg_base,
  fpg_main,
  fpg_form,
  fpg_widget,
  fpg_button,
  fpg_panel;

type

  { Anchored children must follow the size of their parent exactly once, no matter
    how the parent got its new size and in how many steps. }

  TTestAnchorResize = class(TTestCase)
  private
    FForm: TfpgForm;
    FButton: TfpgButton;
    procedure AddButton;
    procedure ResizeByWindowManager(AWidth, AHeight: TfpgCoord);
    procedure CheckButtonSize(AWidth, AHeight: TfpgCoord);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestInitialSizeIsKept;
    procedure TestWidthThenHeight;
    procedure TestHeightThenWidth;
    procedure TestSameDimensionTwice;
    procedure TestMoveAndResize;
    procedure TestWindowManagerResize;
    procedure TestMoveAfterWindowManagerResize;
    procedure TestProgramAndWindowManagerResize;
    procedure TestShrinkBack;
    procedure TestRightBottomAnchorsMove;
    procedure TestNestedParent;
    procedure TestSizeSetInConstructor;
  end;


procedure RegisterTests;


implementation

type
  TFormFriend = class(TfpgForm);

  { Sets its fields directly, like several widgets of the framework do }
  TFixedSizePanel = class(TfpgPanel)
  public
    Child: TfpgButton;
    constructor Create(AOwner: TComponent); override;
  end;


constructor TFixedSizePanel.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FWidth := 200;
  FHeight := 100;
  Child := TfpgButton.Create(self);
  Child.Width := 100;
  Child.Height := 50;
  Child.Anchors := [anLeft, anTop, anRight, anBottom];
end;


procedure RegisterTests;
begin
  RegisterTest(TTestAnchorResize);
end;


{ TTestAnchorResize }

procedure TTestAnchorResize.SetUp;
begin
  inherited SetUp;
  FForm := TfpgForm.Create(nil);
  FForm.Width := 400;
  FForm.Height := 300;
  AddButton;
  FForm.UpdatePosition;
  FButton.UpdatePosition;
  { The window is not shown, so there are no events from the platform }
  TFormFriend(FForm).DoAllocateWindowHandle;
  fpgDeleteMessagesForTarget(FForm);
end;

procedure TTestAnchorResize.TearDown;
begin
  fpgDeleteMessagesForTarget(FForm);
  FreeAndNil(FForm);
  inherited TearDown;
end;

procedure TTestAnchorResize.AddButton;
begin
  FButton := TfpgButton.Create(FForm);
  FButton.Left := 10;
  FButton.Top := 50;
  FButton.Width := 300;
  FButton.Height := 200;
  FButton.Anchors := [anLeft, anTop, anRight, anBottom];
end;

procedure TTestAnchorResize.ResizeByWindowManager(AWidth, AHeight: TfpgCoord);
var
  params: TfpgMessageParams;
begin
  FillChar(params, SizeOf(params), 0);
  params.rect.SetRect(0, 0, AWidth, AHeight);
  fpgSendMessage(nil, FForm, FPGM_RESIZE, params);
end;

procedure TTestAnchorResize.CheckButtonSize(AWidth, AHeight: TfpgCoord);
begin
  AssertEquals('Width', AWidth, FButton.ActualWidth);
  AssertEquals('Height', AHeight, FButton.ActualHeight);
end;

procedure TTestAnchorResize.TestInitialSizeIsKept;
begin
  CheckButtonSize(300, 200);
end;

procedure TTestAnchorResize.TestWidthThenHeight;
begin
  FForm.Width := 450;
  FForm.Height := 360;
  FForm.UpdatePosition;
  CheckButtonSize(350, 260);
end;

procedure TTestAnchorResize.TestHeightThenWidth;
begin
  FForm.Height := 360;
  FForm.Width := 450;
  FForm.UpdatePosition;
  CheckButtonSize(350, 260);
end;

procedure TTestAnchorResize.TestSameDimensionTwice;
begin
  FForm.Width := 450;
  FForm.Width := 500;
  FForm.UpdatePosition;
  CheckButtonSize(400, 200);
end;

procedure TTestAnchorResize.TestMoveAndResize;
begin
  TFormFriend(FForm).MoveAndResize(FForm.Left, FForm.Top, 450, 360);
  CheckButtonSize(350, 260);
end;

procedure TTestAnchorResize.TestWindowManagerResize;
begin
  ResizeByWindowManager(430, 310);
  ResizeByWindowManager(450, 360);
  CheckButtonSize(350, 260);
end;

procedure TTestAnchorResize.TestMoveAfterWindowManagerResize;
begin
  ResizeByWindowManager(450, 360);
  FForm.Left := FForm.Left + 5;
  FForm.UpdatePosition;
  CheckButtonSize(350, 260);
end;

procedure TTestAnchorResize.TestProgramAndWindowManagerResize;
begin
  FForm.Width := 420;
  ResizeByWindowManager(450, 360);
  FForm.UpdatePosition;
  CheckButtonSize(350, 260);
end;

procedure TTestAnchorResize.TestShrinkBack;
begin
  ResizeByWindowManager(450, 360);
  ResizeByWindowManager(420, 330);
  TFormFriend(FForm).MoveAndResize(FForm.Left, FForm.Top, 400, 300);
  CheckButtonSize(300, 200);
end;

procedure TTestAnchorResize.TestRightBottomAnchorsMove;
begin
  FButton.Anchors := [anRight, anBottom];
  FForm.Width := 450;
  FForm.Height := 360;
  FForm.UpdatePosition;
  CheckButtonSize(300, 200);
  AssertEquals('Left', 60, FButton.Left);
  AssertEquals('Top', 110, FButton.Top);
end;

procedure TTestAnchorResize.TestNestedParent;
var
  lPanel: TfpgPanel;
  lChild: TfpgButton;
begin
  lPanel := TfpgPanel.Create(FForm);
  lPanel.Width := 200;
  lPanel.Height := 100;
  lPanel.Anchors := [anLeft, anTop, anRight, anBottom];
  lChild := TfpgButton.Create(lPanel);
  lChild.Width := 100;
  lChild.Height := 50;
  lChild.Anchors := [anLeft, anTop, anRight, anBottom];
  FForm.Width := 450;
  FForm.Height := 360;
  FForm.UpdatePosition;
  AssertEquals('Child width', 150, lChild.ActualWidth);
  AssertEquals('Child height', 110, lChild.ActualHeight);
end;

procedure TTestAnchorResize.TestSizeSetInConstructor;
var
  lPanel: TFixedSizePanel;
begin
  lPanel := TFixedSizePanel.Create(FForm);
  lPanel.Width := 250;
  lPanel.Height := 130;
  lPanel.UpdatePosition;
  AssertEquals('Child width', 150, lPanel.Child.ActualWidth);
  AssertEquals('Child height', 80, lPanel.Child.ActualHeight);
end;


initialization
  RegisterTests;

end.

unit tcmemo;

{$mode objfpc}{$H+}

{ Regression tests for the cursor position of TfpgMemo after mouse events.

  A drag that starts in the text and goes above the first line gave a negative
  cursor line. Backspace then did nothing or raised EStringListError, and the
  selected text could have empty lines that are not in the memo.
}

interface

uses
  fpcunit, testregistry,
  fpg_form, fpg_memo;

type
  TTestMemoMouseCursor = class(TTestCase)
  private
    FForm: TfpgForm;
    FMemo: TfpgMemo;
    procedure MouseDown(const Y: integer);
    procedure DragTo(const Y: integer);
    procedure PressBackspace;
    function LineY(const ALine: integer): integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { A click selects the line below the mouse. }
    procedure TestClickSetsCursorLine;
    { Dragging above the first line stops at the first line. }
    procedure TestDragAboveFirstLineStopsAtFirstLine;
    { Dragging below the last line stops at the last line. }
    procedure TestDragBelowLastLineStopsAtLastLine;
    { The text between both points is selected, and backspace deletes it. }
    procedure TestBackspaceAfterDragAboveDeletesSelection;
    { Clicking in an empty memo gives a valid line. }
    procedure TestClickInEmptyMemo;
  end;

implementation

uses
  Classes, fpg_base, fpg_main;

type
  { grants test access to the protected event handlers }
  TMemoAccess = class(TfpgMemo);


{ TTestMemoMouseCursor }

procedure TTestMemoMouseCursor.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FForm := TfpgForm.Create(nil);
  FMemo := TfpgMemo.Create(FForm);
  FMemo.SetPosition(0, 0, 200, 200);
  FMemo.Lines.Add('one');
  FMemo.Lines.Add('two');
  FMemo.Lines.Add('three');
end;

procedure TTestMemoMouseCursor.TearDown;
begin
  FForm.Free;
end;

{ the middle of a line }
function TTestMemoMouseCursor.LineY(const ALine: integer): integer;
begin
  Result := 3 + (ALine * FMemo.LineHeight) + (FMemo.LineHeight div 2);
end;

procedure TTestMemoMouseCursor.MouseDown(const Y: integer);
begin
  { x is left of the text, so the cursor goes to the start of the line }
  TMemoAccess(FMemo).HandleLMouseDown(0, Y, []);
end;

procedure TTestMemoMouseCursor.DragTo(const Y: integer);
begin
  TMemoAccess(FMemo).HandleMouseMove(0, Y, 1, []);
end;

procedure TTestMemoMouseCursor.PressBackspace;
var
  keycode: word;
  shift: TShiftState;
  consumed: boolean;
begin
  keycode := keyBackSpace;
  shift := [];
  consumed := False;
  TMemoAccess(FMemo).HandleKeyPress(keycode, shift, consumed);
end;

procedure TTestMemoMouseCursor.TestClickSetsCursorLine;
begin
  MouseDown(LineY(1));
  AssertEquals('cursor line', 1, FMemo.CursorLine);
  AssertEquals('cursor pos', 0, FMemo.CursorPos);
end;

procedure TTestMemoMouseCursor.TestDragAboveFirstLineStopsAtFirstLine;
begin
  MouseDown(LineY(1));
  DragTo(-5 * FMemo.LineHeight);
  AssertEquals('cursor line', 0, FMemo.CursorLine);
end;

procedure TTestMemoMouseCursor.TestDragBelowLastLineStopsAtLastLine;
begin
  MouseDown(LineY(1));
  DragTo(LineY(20));
  AssertEquals('cursor line', 2, FMemo.CursorLine);
end;

procedure TTestMemoMouseCursor.TestBackspaceAfterDragAboveDeletesSelection;
begin
  MouseDown(LineY(1));
  DragTo(-5 * FMemo.LineHeight);
  AssertEquals('selection', 'one' + LineEnding, FMemo.SelectionText);
  PressBackspace;
  AssertEquals('lines', 2, FMemo.Lines.Count);
  AssertEquals('first line', 'two', FMemo.Lines[0]);
end;

procedure TTestMemoMouseCursor.TestClickInEmptyMemo;
begin
  FMemo.Lines.Clear;
  MouseDown(LineY(0));
  AssertEquals('cursor line', 0, FMemo.CursorLine);
end;


initialization
  RegisterTest(TTestMemoMouseCursor);

end.

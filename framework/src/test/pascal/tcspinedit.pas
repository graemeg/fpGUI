unit tcspinedit;

{$mode objfpc}{$H+}

{ Regression tests for TfpgSpinEdit / TfpgSpinEditFloat value handling when
  edit focus is lost or Enter is pressed (GitHub issue #149).

  Bugs in the original EditExit behaviour:
  - Empty text set the value to 0 even when 0 was outside MinValue..MaxValue.
  - Out-of-range text silently reverted to the previous value instead of
    clamping to the nearest bound (inconsistent with the Up/Down key
    behaviour, which does clamp).
  - A lone '-' in the edit raised EConvertError via StrToInt.
  - OnChange never fired from EditExit, even when the value changed.
}

interface

uses
  fpcunit, testregistry,
  fpg_spinedit, fpg_edit, fpg_button;

type
  TTestSpinEditExit = class(TTestCase)
  private
    FSpin: TfpgSpinEdit;
    FChangeCount: integer;
    procedure ChangeHandler(Sender: TObject);
    function InnerEdit: TfpgEditInteger;
    procedure TypeTextAndExit(const AText: string);
    procedure TypeTextAndPressEnter(const AText: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { In-range typed text is accepted as the new value. }
    procedure TestInRangeValueAccepted;
    { Empty text must clamp into the range, not blindly become 0. }
    procedure TestEmptyTextClampsIntoRange;
    { Empty text becomes 0 when 0 lies within the range. }
    procedure TestEmptyTextBecomesZeroWhenZeroInRange;
    { Text above MaxValue clamps to MaxValue instead of reverting. }
    procedure TestValueAboveMaxClampsToMax;
    { Text below MinValue clamps to MinValue instead of reverting. }
    procedure TestValueBelowMinClampsToMin;
    { Empty text in a negative-only range clamps to the nearest bound. }
    procedure TestEmptyTextNegativeOnlyRangeClampsToMax;
    { OnChange fires once when the value is clamped to a bound. }
    procedure TestOnChangeFiresWhenValueClamped;
    { OnChange fires when an in-range edit changes the value. }
    procedure TestOnChangeFiresWhenInRangeValueChanges;
    { OnChange must not fire when the value did not change. }
    procedure TestNoOnChangeWhenValueUnchanged;
    { A lone minus sign must not raise EConvertError. }
    procedure TestLoneMinusSignDoesNotRaise;
    { The Enter key path must clamp the same way as focus loss. }
    procedure TestEnterKeyClampsToMax;
  end;

  TTestSpinEditFloatExit = class(TTestCase)
  private
    FSpin: TfpgSpinEditFloat;
    FChangeCount: integer;
    procedure ChangeHandler(Sender: TObject);
    function InnerEdit: TfpgEditFloat;
    procedure TypeTextAndExit(const AText: string);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    { In-range typed text is accepted as the new value. }
    procedure TestInRangeValueAccepted;
    { Empty text must clamp into the range, not blindly become 0. }
    procedure TestEmptyTextClampsIntoRange;
    { Text above MaxValue clamps to MaxValue instead of reverting. }
    procedure TestValueAboveMaxClampsToMax;
    { Text below MinValue clamps to MinValue instead of reverting. }
    procedure TestValueBelowMinClampsToMin;
    { OnChange fires once when the value is clamped to a bound. }
    procedure TestOnChangeFiresWhenValueClamped;
  end;

  { The up and down buttons do not take the focus from the text, so EditExit
    does not run before them. They must use the typed number too. }
  TTestSpinEditButtons = class(TTestCase)
  private
    FSpin: TfpgSpinEdit;
    FChangeCount: integer;
    procedure ChangeHandler(Sender: TObject);
    function  InnerEdit: TfpgEditInteger;
    function  Button(const AUp: Boolean): TfpgButton;
    procedure Click(const AUp: Boolean);
    procedure PressKey(const AKey: word);
    procedure CheckValue(const AExpected: integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestUpUsesTypedText;
    procedure TestDownUsesTypedText;
    procedure TestDownAfterTextAboveMax;
    procedure TestKeyUpUsesTypedText;
    procedure TestKeyDownUsesTypedText;
    { A button that was disabled at the limit works again after typing. }
    procedure TestTypingEnablesButtons;
    procedure TestTypingTheLimitDisablesButton;
    { Typing alone does not change the value. }
    procedure TestTypingDoesNotChangeValue;
    { Without typing, one click is one change. }
    procedure TestOneChangePerClick;
  end;

  { The up and down buttons do not take the focus from the text, so EditExit
    does not run before them. They must use the typed number too. }
  TTestSpinEditFloatButtons = class(TTestCase)
  private
    FSpin: TfpgSpinEditFloat;
    FChangeCount: integer;
    procedure ChangeHandler(Sender: TObject);
    function  InnerEdit: TfpgEditFloat;
    function  Button(const AUp: Boolean): TfpgButton;
    procedure Click(const AUp: Boolean);
    procedure PressKey(const AKey: word);
    procedure CheckValue(const AExpected: integer);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestUpUsesTypedText;
    procedure TestDownUsesTypedText;
    procedure TestDownAfterTextAboveMax;
    procedure TestKeyUpUsesTypedText;
    procedure TestKeyDownUsesTypedText;
    { A button that was disabled at the limit works again after typing. }
    procedure TestTypingEnablesButtons;
    procedure TestTypingTheLimitDisablesButton;
    { Typing alone does not change the value. }
    procedure TestTypingDoesNotChangeValue;
    { Without typing, one click is one change. }
    procedure TestOneChangePerClick;
  end;

implementation

uses
  Classes, fpg_base, fpg_main;

type
  { grants test access to the protected EditExit/EditKeyPress handlers }
  TSpinEditAccess = class(TfpgSpinEdit);
  TSpinEditFloatAccess = class(TfpgSpinEditFloat);


{ TTestSpinEditExit }

procedure TTestSpinEditExit.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FSpin := TfpgSpinEdit.Create(nil);
  FChangeCount := 0;
end;

procedure TTestSpinEditExit.TearDown;
begin
  FSpin.Free;
end;

procedure TTestSpinEditExit.ChangeHandler(Sender: TObject);
begin
  Inc(FChangeCount);
end;

function TTestSpinEditExit.InnerEdit: TfpgEditInteger;
var
  i: integer;
begin
  Result := nil;
  for i := 0 to FSpin.ComponentCount-1 do
    if FSpin.Components[i] is TfpgEditInteger then
    begin
      Result := TfpgEditInteger(FSpin.Components[i]);
      Exit;
    end;
  Fail('TfpgSpinEdit has no internal TfpgEditInteger');
end;

procedure TTestSpinEditExit.TypeTextAndExit(const AText: string);
begin
  InnerEdit.Text := AText;
  TSpinEditAccess(FSpin).EditExit(nil);
end;

procedure TTestSpinEditExit.TypeTextAndPressEnter(const AText: string);
var
  keycode: word;
  shift: TShiftState;
  consumed: Boolean;
begin
  InnerEdit.Text := AText;
  keycode := keyReturn;
  shift := [];
  consumed := False;
  TSpinEditAccess(FSpin).EditKeyPress(nil, keycode, shift, consumed);
end;

procedure TTestSpinEditExit.TestInRangeValueAccepted;
begin
  TypeTextAndExit('42');
  AssertEquals('value', 42, FSpin.Value);
end;

procedure TTestSpinEditExit.TestEmptyTextClampsIntoRange;
begin
  FSpin.MinValue := 10;
  TypeTextAndExit('');
  AssertEquals('value', 10, FSpin.Value);
  AssertEquals('edit text', '10', InnerEdit.Text);
end;

procedure TTestSpinEditExit.TestEmptyTextBecomesZeroWhenZeroInRange;
begin
  FSpin.Value := 50;
  TypeTextAndExit('');
  AssertEquals('value', 0, FSpin.Value);
end;

procedure TTestSpinEditExit.TestValueAboveMaxClampsToMax;
begin
  FSpin.Value := 50;
  TypeTextAndExit('150');
  AssertEquals('value', 100, FSpin.Value);
  AssertEquals('edit text', '100', InnerEdit.Text);
end;

procedure TTestSpinEditExit.TestValueBelowMinClampsToMin;
begin
  FSpin.MinValue := 10;
  FSpin.Value := 50;
  TypeTextAndExit('5');
  AssertEquals('value', 10, FSpin.Value);
end;

procedure TTestSpinEditExit.TestEmptyTextNegativeOnlyRangeClampsToMax;
begin
  FSpin.MinValue := -20;
  FSpin.MaxValue := -5;
  TypeTextAndExit('');
  AssertEquals('value', -5, FSpin.Value);
end;

procedure TTestSpinEditExit.TestOnChangeFiresWhenValueClamped;
begin
  FSpin.Value := 50;
  FSpin.OnChange := @ChangeHandler;
  TypeTextAndExit('150');
  AssertEquals('change count', 1, FChangeCount);
end;

procedure TTestSpinEditExit.TestOnChangeFiresWhenInRangeValueChanges;
begin
  FSpin.Value := 50;
  FSpin.OnChange := @ChangeHandler;
  TypeTextAndExit('60');
  AssertEquals('change count', 1, FChangeCount);
end;

procedure TTestSpinEditExit.TestNoOnChangeWhenValueUnchanged;
begin
  FSpin.Value := 42;
  FSpin.OnChange := @ChangeHandler;
  TypeTextAndExit('42');
  AssertEquals('change count', 0, FChangeCount);
  AssertEquals('value', 42, FSpin.Value);
end;

procedure TTestSpinEditExit.TestLoneMinusSignDoesNotRaise;
begin
  FSpin.Value := 50;
  TypeTextAndExit('-');
  { a lone '-' parses as 0, which lies inside the default 0..100 range }
  AssertEquals('value', 0, FSpin.Value);
end;

procedure TTestSpinEditExit.TestEnterKeyClampsToMax;
begin
  FSpin.Value := 50;
  TypeTextAndPressEnter('150');
  AssertEquals('value', 100, FSpin.Value);
end;


{ TTestSpinEditFloatExit }

procedure TTestSpinEditFloatExit.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FSpin := TfpgSpinEditFloat.Create(nil);
  FSpin.MaxValue := 100;
  FChangeCount := 0;
end;

procedure TTestSpinEditFloatExit.TearDown;
begin
  FSpin.Free;
end;

procedure TTestSpinEditFloatExit.ChangeHandler(Sender: TObject);
begin
  Inc(FChangeCount);
end;

function TTestSpinEditFloatExit.InnerEdit: TfpgEditFloat;
var
  i: integer;
begin
  Result := nil;
  for i := 0 to FSpin.ComponentCount-1 do
    if FSpin.Components[i] is TfpgEditFloat then
    begin
      Result := TfpgEditFloat(FSpin.Components[i]);
      Exit;
    end;
  Fail('TfpgSpinEditFloat has no internal TfpgEditFloat');
end;

procedure TTestSpinEditFloatExit.TypeTextAndExit(const AText: string);
begin
  InnerEdit.Text := AText;
  TSpinEditFloatAccess(FSpin).EditExit(nil);
end;

procedure TTestSpinEditFloatExit.TestInRangeValueAccepted;
begin
  TypeTextAndExit('42');
  AssertEquals('value', 42.0, FSpin.Value, 0.001);
end;

procedure TTestSpinEditFloatExit.TestEmptyTextClampsIntoRange;
begin
  FSpin.MinValue := 10;
  TypeTextAndExit('');
  AssertEquals('value', 10.0, FSpin.Value, 0.001);
end;

procedure TTestSpinEditFloatExit.TestValueAboveMaxClampsToMax;
begin
  FSpin.Value := 50;
  TypeTextAndExit('150');
  AssertEquals('value', 100.0, FSpin.Value, 0.001);
end;

procedure TTestSpinEditFloatExit.TestValueBelowMinClampsToMin;
begin
  FSpin.MinValue := 10;
  FSpin.Value := 50;
  TypeTextAndExit('5');
  AssertEquals('value', 10.0, FSpin.Value, 0.001);
end;

procedure TTestSpinEditFloatExit.TestOnChangeFiresWhenValueClamped;
begin
  FSpin.Value := 50;
  FSpin.OnChange := @ChangeHandler;
  TypeTextAndExit('150');
  AssertEquals('change count', 1, FChangeCount);
end;


{ TTestSpinEditButtons }

procedure TTestSpinEditButtons.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FSpin := TfpgSpinEdit.Create(nil);
  FSpin.MaxValue := 100;
  FChangeCount := 0;
end;

procedure TTestSpinEditButtons.TearDown;
begin
  FSpin.Free;
end;

procedure TTestSpinEditButtons.ChangeHandler(Sender: TObject);
begin
  Inc(FChangeCount);
end;

function TTestSpinEditButtons.InnerEdit: TfpgEditInteger;
var
  i: integer;
begin
  Result := nil;
  for i := 0 to FSpin.ComponentCount-1 do
    if FSpin.Components[i] is TfpgEditInteger then
      Exit(TfpgEditInteger(FSpin.Components[i]));
  Fail('no internal edit');
end;

{ the up button is created first }
function TTestSpinEditButtons.Button(const AUp: Boolean): TfpgButton;
var
  i: integer;
  first: Boolean;
begin
  Result := nil;
  first := True;
  for i := 0 to FSpin.ComponentCount-1 do
    if FSpin.Components[i] is TfpgButton then
    begin
      if first = AUp then
        Exit(TfpgButton(FSpin.Components[i]));
      first := False;
    end;
  Fail('no internal button');
end;

{ the events of a real click, in the same order }
procedure TTestSpinEditButtons.Click(const AUp: Boolean);
var
  btn: TfpgButton;
begin
  btn := Button(AUp);
  if not btn.Enabled then
    Exit;
  btn.OnMouseDown(btn, mbLeft, [], Point(2, 2));
  btn.OnMouseUp(btn, mbLeft, [], Point(2, 2));
  btn.OnClick(btn);
end;

procedure TTestSpinEditButtons.PressKey(const AKey: word);
var
  keycode: word;
  shift: TShiftState;
  consumed: Boolean;
begin
  keycode := AKey;
  shift := [];
  consumed := False;
  TSpinEditAccess(FSpin).EditKeyPress(nil, keycode, shift, consumed);
end;

procedure TTestSpinEditButtons.CheckValue(const AExpected: integer);
begin
  AssertEquals('value', AExpected, FSpin.Value);
end;

procedure TTestSpinEditButtons.TestUpUsesTypedText;
begin
  InnerEdit.Text := '50';
  Click(True);
  CheckValue(51);
end;

procedure TTestSpinEditButtons.TestDownUsesTypedText;
begin
  FSpin.Value := 10;
  InnerEdit.Text := '50';
  Click(False);
  CheckValue(49);
end;

procedure TTestSpinEditButtons.TestDownAfterTextAboveMax;
begin
  FSpin.Value := 10;
  InnerEdit.Text := '150';
  Click(False);
  CheckValue(99);
end;

procedure TTestSpinEditButtons.TestKeyUpUsesTypedText;
begin
  InnerEdit.Text := '50';
  PressKey(keyUp);
  CheckValue(51);
end;

procedure TTestSpinEditButtons.TestKeyDownUsesTypedText;
begin
  FSpin.Value := 10;
  InnerEdit.Text := '50';
  PressKey(keyDown);
  CheckValue(49);
end;

procedure TTestSpinEditButtons.TestTypingEnablesButtons;
begin
  FSpin.Value := 100;
  AssertFalse('up at the maximum', Button(True).Enabled);
  InnerEdit.Text := '50';
  AssertTrue('up after typing', Button(True).Enabled);
  Click(True);
  CheckValue(51);
end;

procedure TTestSpinEditButtons.TestTypingTheLimitDisablesButton;
begin
  FSpin.Value := 50;
  InnerEdit.Text := '100';
  AssertFalse('up', Button(True).Enabled);
  AssertTrue('down', Button(False).Enabled);
end;

procedure TTestSpinEditButtons.TestTypingDoesNotChangeValue;
begin
  FSpin.Value := 10;
  FSpin.OnChange := @ChangeHandler;
  InnerEdit.Text := '50';
  CheckValue(10);
  AssertEquals('change count', 0, FChangeCount);
end;

procedure TTestSpinEditButtons.TestOneChangePerClick;
begin
  FSpin.Value := 10;
  FSpin.OnChange := @ChangeHandler;
  Click(True);
  CheckValue(11);
  AssertEquals('change count', 1, FChangeCount);
end;


{ TTestSpinEditFloatButtons }

procedure TTestSpinEditFloatButtons.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FSpin := TfpgSpinEditFloat.Create(nil);
  FSpin.MaxValue := 100;
  FChangeCount := 0;
end;

procedure TTestSpinEditFloatButtons.TearDown;
begin
  FSpin.Free;
end;

procedure TTestSpinEditFloatButtons.ChangeHandler(Sender: TObject);
begin
  Inc(FChangeCount);
end;

function TTestSpinEditFloatButtons.InnerEdit: TfpgEditFloat;
var
  i: integer;
begin
  Result := nil;
  for i := 0 to FSpin.ComponentCount-1 do
    if FSpin.Components[i] is TfpgEditFloat then
      Exit(TfpgEditFloat(FSpin.Components[i]));
  Fail('no internal edit');
end;

{ the up button is created first }
function TTestSpinEditFloatButtons.Button(const AUp: Boolean): TfpgButton;
var
  i: integer;
  first: Boolean;
begin
  Result := nil;
  first := True;
  for i := 0 to FSpin.ComponentCount-1 do
    if FSpin.Components[i] is TfpgButton then
    begin
      if first = AUp then
        Exit(TfpgButton(FSpin.Components[i]));
      first := False;
    end;
  Fail('no internal button');
end;

{ the events of a real click, in the same order }
procedure TTestSpinEditFloatButtons.Click(const AUp: Boolean);
var
  btn: TfpgButton;
begin
  btn := Button(AUp);
  if not btn.Enabled then
    Exit;
  btn.OnMouseDown(btn, mbLeft, [], Point(2, 2));
  btn.OnMouseUp(btn, mbLeft, [], Point(2, 2));
  btn.OnClick(btn);
end;

procedure TTestSpinEditFloatButtons.PressKey(const AKey: word);
var
  keycode: word;
  shift: TShiftState;
  consumed: Boolean;
begin
  keycode := AKey;
  shift := [];
  consumed := False;
  TSpinEditFloatAccess(FSpin).EditKeyPress(nil, keycode, shift, consumed);
end;

procedure TTestSpinEditFloatButtons.CheckValue(const AExpected: integer);
begin
  AssertEquals('value', AExpected, FSpin.Value, 0.001);
end;

procedure TTestSpinEditFloatButtons.TestUpUsesTypedText;
begin
  InnerEdit.Text := '50';
  Click(True);
  CheckValue(51);
end;

procedure TTestSpinEditFloatButtons.TestDownUsesTypedText;
begin
  FSpin.Value := 10;
  InnerEdit.Text := '50';
  Click(False);
  CheckValue(49);
end;

procedure TTestSpinEditFloatButtons.TestDownAfterTextAboveMax;
begin
  FSpin.Value := 10;
  InnerEdit.Text := '150';
  Click(False);
  CheckValue(99);
end;

procedure TTestSpinEditFloatButtons.TestKeyUpUsesTypedText;
begin
  InnerEdit.Text := '50';
  PressKey(keyUp);
  CheckValue(51);
end;

procedure TTestSpinEditFloatButtons.TestKeyDownUsesTypedText;
begin
  FSpin.Value := 10;
  InnerEdit.Text := '50';
  PressKey(keyDown);
  CheckValue(49);
end;

procedure TTestSpinEditFloatButtons.TestTypingEnablesButtons;
begin
  FSpin.Value := 100;
  AssertFalse('up at the maximum', Button(True).Enabled);
  InnerEdit.Text := '50';
  AssertTrue('up after typing', Button(True).Enabled);
  Click(True);
  CheckValue(51);
end;

procedure TTestSpinEditFloatButtons.TestTypingTheLimitDisablesButton;
begin
  FSpin.Value := 50;
  InnerEdit.Text := '100';
  AssertFalse('up', Button(True).Enabled);
  AssertTrue('down', Button(False).Enabled);
end;

procedure TTestSpinEditFloatButtons.TestTypingDoesNotChangeValue;
begin
  FSpin.Value := 10;
  FSpin.OnChange := @ChangeHandler;
  InnerEdit.Text := '50';
  CheckValue(10);
  AssertEquals('change count', 0, FChangeCount);
end;

procedure TTestSpinEditFloatButtons.TestOneChangePerClick;
begin
  FSpin.Value := 10;
  FSpin.OnChange := @ChangeHandler;
  Click(True);
  CheckValue(11);
  AssertEquals('change count', 1, FChangeCount);
end;


initialization
  RegisterTest(TTestSpinEditExit);
  RegisterTest(TTestSpinEditFloatExit);
  RegisterTest(TTestSpinEditButtons);
  RegisterTest(TTestSpinEditFloatButtons);

end.

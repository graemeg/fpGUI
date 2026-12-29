unit tchybridcanvascolor;

{$mode objfpc}{$H+}

{ Tests that the color of THybridCanvas stays as SetColor left it.

  Agg2D has separate colors for lines and fills. A method that needs only one
  of them must not leave the other one transparent, or a gradient in place, for
  the shape that is painted next. }

interface

uses
  fpcunit, testregistry,
  fpg_base, fpg_hybrid_canvas;

const
  cSize = 40;

type
  TTestHybridCanvasColor = class(TTestCase)
  private
    FBuf: array[0..cSize * cSize - 1] of LongWord;
    FCanvas: THybridCanvas;
    function Px(const x, y: integer): LongWord;
    procedure CheckFillsAreRed;
    procedure CheckLinesAreRed;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFillAfterDrawRectangle;
    procedure TestLineAfterDrawRectangle;
    procedure TestFillAfterGradientFill;
    procedure TestLineAfterGradientFill;
    procedure TestLineAfterTransparentFillRectangle;
    procedure TestDrawRectangleIsNotFilled;
  end;

implementation

uses
  fpg_main;

const
  cRed = TfpgColor($FF0000);
  cHalfRed = TfpgColor($80FF0000);

procedure TTestHybridCanvasColor.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FillChar(FBuf, SizeOf(FBuf), 0);
  FCanvas := THybridCanvas.Create(nil);
  FCanvas.AttachBuffer(@FBuf[0], cSize, cSize, cSize * 4, 1);
  FCanvas.SetColor(cRed);
end;

procedure TTestHybridCanvasColor.TearDown;
begin
  FCanvas.Free;
end;

function TTestHybridCanvasColor.Px(const x, y: integer): LongWord;
begin
  Result := FBuf[y * cSize + x] and $00FFFFFF;
end;

procedure TTestHybridCanvasColor.CheckFillsAreRed;
begin
  FCanvas.FillArc(10, 10, 10, 10, 0, 360);
  AssertEquals('FillArc', $FF0000, Px(15, 15));
  FCanvas.FillRectangle(25, 25, 10, 10);
  AssertEquals('FillRectangle', $FF0000, Px(30, 30));
end;

procedure TTestHybridCanvasColor.CheckLinesAreRed;
begin
  FCanvas.DrawLine(10, 30, 20, 30);
  AssertTrue('DrawLine', (Px(15, 30) shr 16) > 128);
  AssertEquals('DrawLine has only red', 0, Px(15, 30) and $FFFF);
end;

procedure TTestHybridCanvasColor.TestFillAfterDrawRectangle;
begin
  FCanvas.DrawRectangle(0, 0, 5, 5);
  CheckFillsAreRed;
end;

procedure TTestHybridCanvasColor.TestLineAfterDrawRectangle;
begin
  FCanvas.DrawRectangle(0, 0, 5, 5);
  CheckLinesAreRed;
end;

procedure TTestHybridCanvasColor.TestFillAfterGradientFill;
begin
  FCanvas.GradientFill(fpgRect(0, 0, 5, 5), TfpgColor($00FF00), TfpgColor($0000FF), gdVertical);
  CheckFillsAreRed;
end;

procedure TTestHybridCanvasColor.TestLineAfterGradientFill;
begin
  FCanvas.GradientFill(fpgRect(0, 0, 5, 5), TfpgColor($00FF00), TfpgColor($0000FF), gdVertical);
  CheckLinesAreRed;
end;

procedure TTestHybridCanvasColor.TestLineAfterTransparentFillRectangle;
begin
  { an opaque color is copied into the buffer, only a transparent one uses Agg }
  FCanvas.SetColor(cHalfRed);
  FCanvas.FillRectangle(0, 0, 5, 5);
  AssertTrue('fill', Px(2, 2) <> 0);
  FCanvas.DrawLine(10, 30, 20, 30);
  AssertTrue('DrawLine', Px(15, 30) <> 0);
end;

procedure TTestHybridCanvasColor.TestDrawRectangleIsNotFilled;
begin
  FCanvas.DrawRectangle(5, 5, 20, 20);
  AssertTrue('outline', Px(5, 15) <> 0);
  AssertEquals('inside', 0, Px(15, 15));
end;

initialization
  RegisterTest(TTestHybridCanvasColor);

end.

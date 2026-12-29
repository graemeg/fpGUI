unit tchybridcanvasarc;

{$mode objfpc}{$H+}

{ Tests for DrawArc and FillArc of THybridCanvas.

  Both take degrees: a1 is the start, counted counter-clockwise from 3 o'clock,
  and a2 is the extent, which may be negative. This is what the X11 and GDI
  canvases do. THybridCanvas gave the degrees to a method that needs radians. }

interface

uses
  fpcunit, testregistry,
  fpg_base, fpg_hybrid_canvas;

const
  cSize = 60;

type
  TTestHybridCanvasArc = class(TTestCase)
  private
    FBuf: array[0..cSize * cSize - 1] of LongWord;
    FCanvas: THybridCanvas;
    { Which quarters of the circle are painted, counter-clockwise from the
      upper right one: 'X' is painted, '.' is not. }
    function PaintedQuarters(const ADistance: integer): string;
    function Red(const x, y: integer): integer;
    function FilledQuarters: string;
    function OutlinedQuarters: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestFillFirstQuarter;
    procedure TestFillStartAngle;
    procedure TestFillThreeQuarters;
    procedure TestFillNegativeExtent;
    procedure TestFillWholeCircle;
    procedure TestFillNothing;
    procedure TestDrawFirstQuarter;
    procedure TestDrawHalf;
    procedure TestDrawNegativeExtent;
    procedure TestDrawWholeCircle;
    { An arc does not change the color of what is painted after it. }
    procedure TestFillAfterDraw;
    procedure TestDrawAfterFill;
    { A 1 pixel outline is one solid pixel wide and stays inside its box. }
    procedure TestDrawOutlineIsCrisp;
    procedure TestDrawOutlineStaysInsideBox;
    procedure TestDrawSmallestOutline;
    procedure TestFillEllipse;
    procedure TestDrawEllipse;
    { A partial fill goes through the center, it is not closed with a chord. }
    procedure TestFillIsPie;
    procedure TestStartAngleOutsideCircle;
    { More than a whole circle is the same as a whole circle. }
    procedure TestExtentBeyondCircle;
  end;

implementation

uses
  fpg_main;

const
  cRed = TfpgColor($FF0000);

procedure TTestHybridCanvasArc.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FillChar(FBuf, SizeOf(FBuf), 0);
  FCanvas := THybridCanvas.Create(nil);
  FCanvas.AttachBuffer(@FBuf[0], cSize, cSize, cSize * 4, 1);
  FCanvas.SetColor(cRed);
end;

procedure TTestHybridCanvasArc.TearDown;
begin
  FCanvas.Free;
end;

function TTestHybridCanvasArc.PaintedQuarters(const ADistance: integer): string;
const
  cX: array[1..4] of integer = (1, -1, -1, 1);
  cY: array[1..4] of integer = (-1, -1, 1, 1);
var
  i, x, y, dx, dy: integer;
begin
  Result := '....';
  for i := 1 to 4 do
  begin
    x := (cSize div 2) + (cX[i] * ADistance);
    y := (cSize div 2) + (cY[i] * ADistance);
    { the line of an outline is thin, look around the point }
    for dy := -1 to 1 do
      for dx := -1 to 1 do
        if (FBuf[(y + dy) * cSize + x + dx] and $00FFFFFF) <> 0 then
          Result[i] := 'X';
  end;
end;

function TTestHybridCanvasArc.Red(const x, y: integer): integer;
begin
  Result := (FBuf[y * cSize + x] shr 16) and $FF;
end;

function TTestHybridCanvasArc.FilledQuarters: string;
begin
  Result := PaintedQuarters(10);
end;

{ 14 pixels in both directions is 20 from the center, the radius of the arcs }
function TTestHybridCanvasArc.OutlinedQuarters: string;
begin
  Result := PaintedQuarters(14);
end;

procedure TTestHybridCanvasArc.TestFillFirstQuarter;
begin
  FCanvas.FillArc(10, 10, 40, 40, 0, 90);
  AssertEquals('X...', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestFillStartAngle;
begin
  FCanvas.FillArc(10, 10, 40, 40, 180, 90);
  AssertEquals('..X.', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestFillThreeQuarters;
begin
  FCanvas.FillArc(10, 10, 40, 40, 0, 270);
  AssertEquals('XXX.', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestFillNegativeExtent;
begin
  FCanvas.FillArc(10, 10, 40, 40, 0, -90);
  AssertEquals('...X', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestFillWholeCircle;
begin
  FCanvas.FillArc(10, 10, 40, 40, 0, 360);
  AssertEquals('XXXX', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestFillNothing;
begin
  FCanvas.FillArc(10, 10, 40, 40, 45, 0);
  AssertEquals('....', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestDrawFirstQuarter;
begin
  FCanvas.DrawArc(10, 10, 40, 40, 0, 90);
  AssertEquals('outline', 'X...', OutlinedQuarters);
  AssertEquals('inside', '....', PaintedQuarters(6));
end;

procedure TTestHybridCanvasArc.TestDrawHalf;
begin
  FCanvas.DrawArc(10, 10, 40, 40, 180, 180);
  AssertEquals('..XX', OutlinedQuarters);
end;

procedure TTestHybridCanvasArc.TestDrawNegativeExtent;
begin
  FCanvas.DrawArc(10, 10, 40, 40, 270, -270);
  AssertEquals('XXX.', OutlinedQuarters);
end;

procedure TTestHybridCanvasArc.TestDrawWholeCircle;
begin
  FCanvas.DrawArc(10, 10, 40, 40, 0, 360);
  AssertEquals('outline', 'XXXX', OutlinedQuarters);
  AssertEquals('inside', '....', PaintedQuarters(6));
end;

procedure TTestHybridCanvasArc.TestFillAfterDraw;
begin
  FCanvas.DrawArc(0, 0, 4, 4, 0, 360);
  FCanvas.FillArc(10, 10, 40, 40, 0, 360);
  AssertEquals('XXXX', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestDrawAfterFill;
begin
  FCanvas.FillArc(0, 0, 4, 4, 0, 360);
  FCanvas.DrawArc(10, 10, 40, 40, 0, 360);
  AssertEquals('XXXX', OutlinedQuarters);
end;

procedure TTestHybridCanvasArc.TestDrawOutlineIsCrisp;
begin
  FCanvas.DrawArc(10, 10, 40, 40, 0, 360);
  { the row through the center crosses the outline at both sides of the box }
  AssertTrue('left edge is solid', Red(10, 30) > 230);
  AssertTrue('right edge is solid', Red(49, 30) > 230);
  AssertTrue('inside the left edge', Red(11, 30) < 25);
  AssertTrue('inside the right edge', Red(48, 30) < 25);
end;

procedure TTestHybridCanvasArc.TestDrawOutlineStaysInsideBox;
var
  i: integer;
begin
  FCanvas.DrawArc(10, 10, 40, 40, 0, 360);
  for i := 0 to cSize - 1 do
  begin
    AssertEquals('left of the box', 0, Red(9, i));
    AssertEquals('right of the box', 0, Red(50, i));
    AssertEquals('above the box', 0, Red(i, 9));
    AssertEquals('below the box', 0, Red(i, 50));
  end;
end;

procedure TTestHybridCanvasArc.TestDrawSmallestOutline;
begin
  FCanvas.DrawArc(10, 10, 1, 1, 0, 360);
  AssertTrue('a 1 x 1 outline is a dot', Red(10, 10) > 128);
end;

procedure TTestHybridCanvasArc.TestFillEllipse;
begin
  FCanvas.FillArc(10, 20, 40, 20, 0, 360);
  AssertEquals('near the left end', 255, Red(13, 30));
  AssertEquals('near the right end', 255, Red(46, 30));
  AssertEquals('near the top', 255, Red(30, 22));
  AssertEquals('near the bottom', 255, Red(30, 37));
  AssertEquals('above', 0, Red(30, 18));
  AssertEquals('below', 0, Red(30, 41));
end;

procedure TTestHybridCanvasArc.TestDrawEllipse;
begin
  FCanvas.DrawArc(10, 20, 40, 20, 0, 360);
  AssertTrue('left', Red(10, 30) > 128);
  AssertTrue('right', Red(49, 30) > 128);
  AssertTrue('top', Red(30, 20) > 128);
  AssertTrue('bottom', Red(30, 39) > 128);
  AssertEquals('inside', 0, Red(30, 30));
end;

procedure TTestHybridCanvasArc.TestFillIsPie;
begin
  FCanvas.FillArc(10, 10, 40, 40, 0, 90);
  { between the center and the chord from 3 to 12 o'clock }
  AssertEquals('near the center', 255, Red(33, 26));
end;

procedure TTestHybridCanvasArc.TestStartAngleOutsideCircle;
begin
  FCanvas.FillArc(10, 10, 40, 40, 450, 90);
  AssertEquals('450 is 90', '.X..', FilledQuarters);
  FillChar(FBuf, SizeOf(FBuf), 0);
  FCanvas.FillArc(10, 10, 40, 40, -90, 90);
  AssertEquals('-90 is 270', '...X', FilledQuarters);
end;

procedure TTestHybridCanvasArc.TestExtentBeyondCircle;
const
  cExtent: array[1..2] of integer = (450, -450);
var
  whole: array[0..cSize * cSize - 1] of LongWord;
  i: integer;
begin
  for i := 1 to 2 do
  begin
    FillChar(FBuf, SizeOf(FBuf), 0);
    FCanvas.FillArc(10, 10, 40, 40, 0, 360 * cExtent[i] div 450);
    whole := FBuf;
    FillChar(FBuf, SizeOf(FBuf), 0);
    FCanvas.FillArc(10, 10, 40, 40, 0, cExtent[i]);
    AssertTrue('fill', CompareByte(whole, FBuf, SizeOf(FBuf)) = 0);

    FillChar(FBuf, SizeOf(FBuf), 0);
    FCanvas.DrawArc(10, 10, 40, 40, 0, 360 * cExtent[i] div 450);
    whole := FBuf;
    FillChar(FBuf, SizeOf(FBuf), 0);
    FCanvas.DrawArc(10, 10, 40, 40, 0, cExtent[i]);
    AssertTrue('outline', CompareByte(whole, FBuf, SizeOf(FBuf)) = 0);
  end;
end;

initialization
  RegisterTest(TTestHybridCanvasArc);

end.

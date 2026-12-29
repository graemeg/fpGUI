unit tcstretchdraw;

{$mode objfpc}{$H+}

{ Tests for TfpgCanvasBase.StretchDraw, rendered with THybridCanvas into a
  caller-owned buffer. }

interface

uses
  Classes, SysUtils,
  fpcunit, testregistry,
  fpg_base, fpg_main, fpg_extinterpolation, fpg_hybrid_canvas;

const
  cSize = 40;
  cBack = LongWord($FF202020);

type
  TTestStretchDraw = class(TTestCase)
  private
    FBuf: array[0..cSize * cSize - 1] of LongWord;
    FCanvas: THybridCanvas;
    FImage: TfpgImage;
    function Px(x, y: integer): LongWord;
    procedure CreateSolidImage(AWidth, AHeight: integer; AColor: LongWord);
    { Every pixel in the rectangle must be AColor and all others cBack }
    procedure CheckOnly(x, y, w, h: integer; AColor: LongWord);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestOpaqueImageFillsTarget;
    procedure TestTransparentImageDrawsNothing;
    procedure TestHalfTransparentImageIsBlended;
    procedure TestTransparentPixelsDoNotTintEdges;
    procedure TestMaskIsUsed;
    procedure TestClipRect;
    procedure TestPartlyOutsideBuffer;
    procedure TestScale2;
    procedure TestSameSizeKeepsPixels;
    procedure TestNamedColorValueIsPlainPixel;
    procedure TestFilterIsReusableForOtherSizes;
    procedure TestEmptySizeAndNil;
  end;

implementation

procedure TTestStretchDraw.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FImage := nil;
  FillDWord(FBuf, Length(FBuf), cBack);
  FCanvas := THybridCanvas.Create(nil);
  FCanvas.AttachBuffer(@FBuf[0], cSize, cSize, cSize * 4, 1);
end;

procedure TTestStretchDraw.TearDown;
begin
  FImage.Free;
  FCanvas.Free;
end;

function TTestStretchDraw.Px(x, y: integer): LongWord;
begin
  Result := FBuf[y * cSize + x];
end;

procedure TTestStretchDraw.CreateSolidImage(AWidth, AHeight: integer; AColor: LongWord);
begin
  FreeAndNil(FImage);
  FImage := TfpgImage.Create;
  FImage.AllocateImage(32, AWidth, AHeight);
  FillDWord(FImage.ImageData^, AWidth * AHeight, AColor);
  FImage.UpdateImage;
end;

procedure TTestStretchDraw.CheckOnly(x, y, w, h: integer; AColor: LongWord);
var
  px1, py1: integer;
  expected: LongWord;
begin
  for py1 := 0 to cSize - 1 do
    for px1 := 0 to cSize - 1 do
    begin
      expected := cBack;
      if (px1 >= x) and (px1 < x + w) and (py1 >= y) and (py1 < y + h) then
        expected := AColor;
      if Px(px1, py1) <> expected then
        Fail(Format('pixel (%d,%d): expected %.8x but was %.8x',
          [px1, py1, expected, Px(px1, py1)]));
    end;
end;

procedure TTestStretchDraw.TestOpaqueImageFillsTarget;
begin
  CreateSolidImage(4, 4, $FF4080C0);
  FCanvas.StretchDraw(5, 6, 20, 15, FImage);
  CheckOnly(5, 6, 20, 15, $FF4080C0);
end;

procedure TTestStretchDraw.TestTransparentImageDrawsNothing;
begin
  CreateSolidImage(4, 4, $00FF0000);
  FCanvas.StretchDraw(5, 6, 20, 15, FImage);
  CheckOnly(0, 0, 0, 0, cBack);
end;

procedure TTestStretchDraw.TestHalfTransparentImageIsBlended;
begin
  CreateSolidImage(4, 4, $80FF0000);
  FCanvas.StretchDraw(5, 6, 20, 15, FImage);
  { the same as DrawImage makes of such a pixel }
  FCanvas.DrawImage(0, 0, FImage);
  AssertEquals('blended', HexStr(Px(0, 0), 8), HexStr(Px(15, 12), 8));
  AssertTrue('not opaque red', Px(15, 12) <> $FFFF0000);
end;

procedure TTestStretchDraw.TestTransparentPixelsDoNotTintEdges;
var
  i: integer;
begin
  { left half opaque white, right half transparent black: the color of the
    transparent pixels must not darken the edge }
  CreateSolidImage(4, 4, $FFFFFFFF);
  for i := 0 to 15 do
    if i mod 4 >= 2 then
      PLongWord(FImage.ImageData)[i] := $00000000;
  FillDWord(FBuf, Length(FBuf), $FFFFFFFF);
  FCanvas.StretchDraw(0, 0, cSize, cSize, FImage);
  for i := 0 to High(FBuf) do
    if FBuf[i] <> $FFFFFFFF then
      Fail(Format('pixel %d is %.8x', [i, FBuf[i]]));
end;

procedure TTestStretchDraw.TestMaskIsUsed;
begin
  CreateSolidImage(8, 8, $00FF0000);
  FImage.AllocateMask;
  FillChar(FImage.MaskData^, FImage.MaskDataSize, $FF);
  FCanvas.StretchDraw(0, 0, 16, 16, FImage);
  CheckOnly(0, 0, 16, 16, $FFFF0000);
  FillDWord(FBuf, Length(FBuf), cBack);
  FillChar(FImage.MaskData^, FImage.MaskDataSize, 0);
  FCanvas.StretchDraw(0, 0, 16, 16, FImage);
  CheckOnly(0, 0, 0, 0, cBack);
end;

procedure TTestStretchDraw.TestClipRect;
begin
  CreateSolidImage(4, 4, $FF4080C0);
  FCanvas.SetClipRect(fpgRect(8, 9, 7, 5));
  FCanvas.StretchDraw(5, 6, 20, 15, FImage);
  CheckOnly(8, 9, 7, 5, $FF4080C0);
end;

procedure TTestStretchDraw.TestPartlyOutsideBuffer;
begin
  CreateSolidImage(4, 4, $FF4080C0);
  FCanvas.StretchDraw(-5, -6, 20, 15, FImage);
  CheckOnly(0, 0, 15, 9, $FF4080C0);
end;

procedure TTestStretchDraw.TestScale2;
begin
  { logical units: twice the size in device pixels, up to the last one }
  CreateSolidImage(4, 4, $FF4080C0);
  FCanvas.AttachBuffer(@FBuf[0], cSize, cSize, cSize * 4, 2);
  FCanvas.SetClipRect(fpgRect(0, 0, 10, 20));
  FCanvas.StretchDraw(3, 2, 9, 6, FImage);
  CheckOnly(6, 4, 14, 12, $FF4080C0);
end;

procedure TTestStretchDraw.TestSameSizeKeepsPixels;
var
  i: integer;
begin
  { the box filter has no influence of neighbours at scale 1 }
  CreateSolidImage(8, 8, 0);
  for i := 0 to 63 do
    PLongWord(FImage.ImageData)[i] := $FF000000 or LongWord(i * 263171);
  FCanvas.InterpolationFilter := TBoxInterpolation.Create;
  FCanvas.StretchDraw(2, 3, 8, 8, FImage);
  for i := 0 to 63 do
    AssertEquals('pixel ' + IntToStr(i), HexStr(PLongWord(FImage.ImageData)[i], 8),
      HexStr(Px(2 + i mod 8, 3 + i div 8), 8));
end;

procedure TTestStretchDraw.TestNamedColorValueIsPlainPixel;
begin
  { $80000001 is also the value of a named color; in an image it is a half
    transparent, almost black pixel }
  CreateSolidImage(4, 4, $80000001);
  FCanvas.StretchDraw(0, 0, 8, 8, FImage);
  CheckOnly(0, 0, 8, 8, $FF101010);
end;

procedure TTestStretchDraw.TestFilterIsReusableForOtherSizes;
begin
  FCanvas.InterpolationFilter := TBoxInterpolation.Create;
  CreateSolidImage(2, 2, $FF4080C0);
  FCanvas.StretchDraw(0, 0, 4, 4, FImage);
  CreateSolidImage(8, 16, $FFC08040);
  FCanvas.StretchDraw(0, 0, 32, 30, FImage);
  CheckOnly(0, 0, 32, 30, $FFC08040);
end;

procedure TTestStretchDraw.TestEmptySizeAndNil;
begin
  CreateSolidImage(4, 4, $FF4080C0);
  FCanvas.StretchDraw(5, 5, 0, 10, FImage);
  FCanvas.StretchDraw(5, 5, 10, 0, FImage);
  FCanvas.StretchDraw(5, 5, -3, 10, FImage);
  FCanvas.StretchDraw(5, 5, 10, 10, nil);
  CheckOnly(0, 0, 0, 0, cBack);
end;

initialization
  RegisterTest(TTestStretchDraw);

end.

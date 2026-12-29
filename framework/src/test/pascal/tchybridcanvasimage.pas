unit tchybridcanvasimage;

{$mode objfpc}{$H+}

{ Tests for THybridCanvas.DrawImagePart.

  An unscaled image is blended straight into the pixel buffer. The result must
  be identical to what the AggPas image pipeline renders, so every test draws
  the same image with Agg2D.transformImage into a second buffer and compares
  all pixels, including those that must stay untouched. }

interface

uses
  Classes, SysUtils,
  fpcunit, testregistry,
  fpg_base, fpg_main, fpg_hybrid_canvas;

const
  cBufW = 48;
  cBufH = 40;

type
  TPixelBuffer = array[0..cBufW * cBufH - 1] of LongWord;

  TTestHybridCanvasImage = class(TTestCase)
  private
    FBuf: TPixelBuffer;
    FExpected: TPixelBuffer;
    FCanvas: THybridCanvas;
    FImage: TfpgImage;
    procedure FillBuffers(AOrMask: LongWord);
    procedure CreateTestImage(AWidth, AHeight: integer);
    procedure AddTestMask;
    { Draws with the canvas and with AggPas, then compares the buffers }
    procedure CheckDraw(x, y, xi, yi, w, h: integer; AScale: integer = 1);
    procedure CheckDrawClipped(const AClip: TfpgRect; x, y, xi, yi, w, h: integer; AScale: integer = 1);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTransparentHalfAndOpaquePixel;
    procedure TestEveryAlphaValue;
    procedure TestTransparentDestination;
    procedure TestPartOfImage;
    procedure TestSourceOutsideImage;
    procedure TestClippedByBuffer;
    procedure TestClippedByClipRect;
    procedure TestSingleRowAndColumn;
    procedure TestEmptySize;
    procedure TestMaskedImage;
    procedure TestMaskedImagePartAndClip;
    procedure TestMaskChangeIsVisible;
    procedure TestScale2;
  end;

implementation

uses
  agg_basics, agg_2D;

procedure TTestHybridCanvasImage.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FImage := nil;
  FCanvas := THybridCanvas.Create(nil);
  FillBuffers($FF000000);
end;

procedure TTestHybridCanvasImage.TearDown;
begin
  FImage.Free;
  FCanvas.Free;
end;

procedure TTestHybridCanvasImage.FillBuffers(AOrMask: LongWord);
var
  i: integer;
begin
  for i := 0 to High(FBuf) do
    FBuf[i] := LongWord((Int64(i) * 2654435761) and $FFFFFFFF) or AOrMask;
  FExpected := FBuf;
end;

procedure TTestHybridCanvasImage.CreateTestImage(AWidth, AHeight: integer);
var
  i: integer;
  a: LongWord;
begin
  FreeAndNil(FImage);
  FImage := TfpgImage.Create;
  FImage.AllocateImage(32, AWidth, AHeight);
  for i := 0 to AWidth * AHeight - 1 do
  begin
    { all alpha values, with many fully transparent and fully opaque pixels }
    case i mod 4 of
      0: a := 0;
      1: a := 255;
      else
        a := (i * 7) and $FF;
    end;
    PLongWord(FImage.ImageData)[i] := (a shl 24)
      or LongWord((Int64(i) * 40503 * 77) and $FFFFFF);
  end;
  FImage.UpdateImage;
end;

procedure TTestHybridCanvasImage.AddTestMask;
var
  i: integer;
begin
  FImage.AllocateMask;
  for i := 0 to FImage.MaskDataSize - 1 do
    PByte(FImage.MaskData)[i] := (i * 37 + $65) and $FF;
end;

procedure TTestHybridCanvasImage.CheckDraw(x, y, xi, yi, w, h: integer; AScale: integer);
begin
  CheckDrawClipped(fpgRect(0, 0, cBufW div AScale, cBufH div AScale), x, y, xi, yi, w, h, AScale);
end;

procedure TTestHybridCanvasImage.CheckDrawClipped(const AClip: TfpgRect;
  x, y, xi, yi, w, h: integer; AScale: integer);
var
  agg: Agg2D;
  aggImg: agg_2D.Image;
  pixels: array of LongWord;
  stride, row, col, i: integer;
begin
  { Agg2D has no 1-bit masks: apply the mask to the alpha channel first }
  SetLength(pixels, FImage.Width * FImage.Height);
  Move(FImage.ImageData^, pixels[0], Length(pixels) * SizeOf(LongWord));
  if FImage.Masked then
  begin
    stride := ((FImage.Width + 31) div 32) * 4;
    for row := 0 to FImage.Height - 1 do
      for col := 0 to FImage.Width - 1 do
      begin
        i := row * FImage.Width + col;
        if PByte(FImage.MaskData)[row * stride + col div 8] and ($80 shr (col mod 8)) = 0 then
          pixels[i] := pixels[i] and $00FFFFFF
        else
          pixels[i] := pixels[i] or $FF000000;
      end;
  end;

  agg.Construct;
  agg.attach(int8u_ptr(@FExpected[0]), cBufW, cBufH, cBufW * 4);
  if AScale > 1 then
    agg.scale(AScale, AScale);
  agg.clipBox(AClip.Left * AScale, AClip.Top * AScale,
    (AClip.Left + AClip.Width) * AScale, (AClip.Top + AClip.Height) * AScale);
  aggImg.Construct(int8u_ptr(@pixels[0]), FImage.Width, FImage.Height, FImage.Width * 4);
  agg.transformImage(@aggImg, xi, yi, xi + w, yi + h, x, y, x + w, y + h);
  aggImg.Destruct;
  agg.Destruct;

  FCanvas.AttachBuffer(@FBuf[0], cBufW, cBufH, cBufW * 4, AScale);
  FCanvas.SetClipRect(AClip);
  FCanvas.DrawImagePart(x, y, FImage, xi, yi, w, h);

  for i := 0 to High(FBuf) do
    if FBuf[i] <> FExpected[i] then
      Fail(Format('pixel (%d,%d): expected %.8x but was %.8x',
        [i mod cBufW, i div cBufW, FExpected[i], FBuf[i]]));
end;

procedure TTestHybridCanvasImage.TestTransparentHalfAndOpaquePixel;
begin
  { fixed values, independent of AggPas }
  FImage := TfpgImage.Create;
  FImage.AllocateImage(32, 3, 1);
  PLongWord(FImage.ImageData)[0] := $00FF0000;
  PLongWord(FImage.ImageData)[1] := $80FF0000;
  PLongWord(FImage.ImageData)[2] := $FFFF0000;
  FImage.UpdateImage;
  FillChar(FBuf, SizeOf(FBuf), $FF);
  FCanvas.AttachBuffer(@FBuf[0], cBufW, cBufH, cBufW * 4, 1);
  FCanvas.DrawImage(1, 0, FImage);
  AssertEquals('left of image', $FFFFFFFF, FBuf[0]);
  AssertEquals('transparent', $FFFFFFFF, FBuf[1]);
  AssertEquals('half', $FFFF7F7F, FBuf[2]);
  AssertEquals('opaque', $FFFF0000, FBuf[3]);
  AssertEquals('right of image', $FFFFFFFF, FBuf[4]);
end;

procedure TTestHybridCanvasImage.TestEveryAlphaValue;
var
  i: integer;
begin
  CreateTestImage(32, 32);
  for i := 0 to 1023 do
    PLongWord(FImage.ImageData)[i] := (LongWord(i and $FF) shl 24)
      or (PLongWord(FImage.ImageData)[i] and $00FFFFFF);
  CheckDraw(5, 3, 0, 0, 32, 32);
end;

procedure TTestHybridCanvasImage.TestTransparentDestination;
begin
  { an offscreen buffer may itself be (partly) transparent }
  FillBuffers(0);
  CreateTestImage(32, 32);
  CheckDraw(5, 3, 0, 0, 32, 32);
end;

procedure TTestHybridCanvasImage.TestPartOfImage;
begin
  CreateTestImage(33, 17);
  CheckDraw(7, 9, 3, 2, 20, 11);
end;

procedure TTestHybridCanvasImage.TestSourceOutsideImage;
begin
  CreateTestImage(20, 10);
  CheckDraw(10, 10, -4, -3, 30, 20);
  CheckDraw(10, 10, 15, 6, 20, 10);
  CheckDraw(10, 10, 20, 10, 5, 5);
end;

procedure TTestHybridCanvasImage.TestClippedByBuffer;
begin
  CreateTestImage(20, 10);
  CheckDraw(-5, -4, 0, 0, 20, 10);
  CheckDraw(cBufW - 8, cBufH - 3, 0, 0, 20, 10);
  CheckDraw(-30, 0, 0, 0, 20, 10);
  CheckDraw(cBufW + 1, 0, 0, 0, 20, 10);
end;

procedure TTestHybridCanvasImage.TestClippedByClipRect;
begin
  CreateTestImage(20, 10);
  CheckDrawClipped(fpgRect(12, 11, 6, 4), 8, 8, 0, 0, 20, 10);
  CheckDrawClipped(fpgRect(12, 11, 6, 4), 8, 8, 2, 1, 15, 8);
  CheckDrawClipped(fpgRect(0, 0, 5, 5), 8, 8, 0, 0, 20, 10);
end;

procedure TTestHybridCanvasImage.TestSingleRowAndColumn;
begin
  CreateTestImage(30, 1);
  CheckDraw(4, 4, 0, 0, 30, 1);
  CreateTestImage(1, 30);
  CheckDraw(4, 4, 0, 0, 1, 30);
end;

procedure TTestHybridCanvasImage.TestEmptySize;
begin
  CreateTestImage(20, 10);
  FCanvas.AttachBuffer(@FBuf[0], cBufW, cBufH, cBufW * 4, 1);
  FCanvas.DrawImagePart(4, 4, FImage, 0, 0, 0, 10);
  FCanvas.DrawImagePart(4, 4, FImage, 0, 0, 20, 0);
  AssertTrue('buffer untouched', CompareMem(@FBuf[0], @FExpected[0], SizeOf(FBuf)));
end;

procedure TTestHybridCanvasImage.TestMaskedImage;
begin
  { wider than 32 pixels: a mask row is padded to 32 bits }
  CreateTestImage(37, 12);
  AddTestMask;
  CheckDraw(3, 5, 0, 0, 37, 12);
end;

procedure TTestHybridCanvasImage.TestMaskedImagePartAndClip;
begin
  CreateTestImage(37, 12);
  AddTestMask;
  CheckDrawClipped(fpgRect(6, 7, 25, 6), 3, 5, 5, 2, 30, 9);
end;

procedure TTestHybridCanvasImage.TestMaskChangeIsVisible;
begin
  { MaskData is a plain pointer, so the canvas is not told about changes }
  CreateTestImage(20, 10);
  AddTestMask;
  CheckDraw(3, 5, 0, 0, 20, 10);
  FillChar(FImage.MaskData^, FImage.MaskDataSize, $F0);
  CheckDraw(3, 5, 0, 0, 20, 10);
end;

procedure TTestHybridCanvasImage.TestScale2;
begin
  { a Retina buffer still needs the interpolation of AggPas }
  CreateTestImage(12, 9);
  CheckDraw(3, 4, 0, 0, 12, 9, 2);
end;

initialization
  RegisterTest(TTestHybridCanvasImage);

end.

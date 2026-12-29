unit tcimgfmt_bmp;

{$mode objfpc}{$H+}

{ Tests for reading indexed BMP images. The images are built in memory. }

interface

uses
  Classes, SysUtils,
  fpcunit, testregistry,
  fpg_base, fpg_main, fpg_imgfmt_bmp;

type
  TTestImgFmtBMP = class(TTestCase)
  private
    FStream: TMemoryStream;
    FImage: TfpgImage;
    procedure WriteBytes(const AValues: array of byte);
    { Windows header, with AHeaderSize bytes for the info header }
    procedure WriteWinHeader(AWidth, AHeight, ABitCount, AColors, ADataSize: integer;
      AHeaderSize: integer = 40);
    { the OS/2 1.x variant that DocView uses for bitmaps in INF files }
    procedure WriteOS2Header(AWidth, AHeight, ABitCount, AColors, ADataSize: integer);
    procedure Load;
    procedure CheckPixel(x, y: integer; AExpected: LongWord);
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure Test1BitIsLoadedAs32Bit;
    procedure Test1BitWiderThan32Pixels;
    procedure Test1BitWithLongHeader;
    procedure Test1BitOS2;
    procedure Test4BitPaletteIsOpaque;
    procedure Test8BitPaletteIsOpaque;
  end;

implementation

procedure TTestImgFmtBMP.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FStream := TMemoryStream.Create;
  FImage := nil;
end;

procedure TTestImgFmtBMP.TearDown;
begin
  FImage.Free;
  FStream.Free;
end;

procedure TTestImgFmtBMP.WriteBytes(const AValues: array of byte);
begin
  FStream.WriteBuffer(AValues[0], Length(AValues));
end;

procedure TTestImgFmtBMP.WriteWinHeader(AWidth, AHeight, ABitCount, AColors,
  ADataSize: integer; AHeaderSize: integer);
var
  offset, i: integer;
begin
  offset := 14 + AHeaderSize + AColors * 4;
  WriteBytes([Ord('B'), Ord('M')]);
  FStream.WriteDWord(NtoLE(DWord(offset + ADataSize)));
  FStream.WriteDWord(0);
  FStream.WriteDWord(NtoLE(DWord(offset)));
  FStream.WriteDWord(NtoLE(DWord(AHeaderSize)));
  FStream.WriteDWord(NtoLE(DWord(AWidth)));
  FStream.WriteDWord(NtoLE(DWord(AHeight)));
  FStream.WriteWord(NtoLE(Word(1)));
  FStream.WriteWord(NtoLE(Word(ABitCount)));
  for i := 1 to 6 do
    FStream.WriteDWord(0);
  for i := 41 to AHeaderSize do
    FStream.WriteByte($EE);
end;

procedure TTestImgFmtBMP.WriteOS2Header(AWidth, AHeight, ABitCount, AColors,
  ADataSize: integer);
var
  offset: integer;
begin
  offset := 26 + AColors * 3;
  WriteBytes([Ord('b'), Ord('M')]);
  FStream.WriteDWord(NtoLE(DWord(offset + ADataSize)));
  FStream.WriteDWord(0);
  FStream.WriteDWord(NtoLE(DWord(offset)));
  FStream.WriteDWord(NtoLE(DWord(12)));
  FStream.WriteWord(NtoLE(Word(AWidth)));
  FStream.WriteWord(NtoLE(Word(AHeight)));
  FStream.WriteWord(NtoLE(Word(1)));
  FStream.WriteWord(NtoLE(Word(ABitCount)));
end;

procedure TTestImgFmtBMP.Load;
begin
  FImage := CreateImage_BMP(FStream.Memory, FStream.Size);
  AssertNotNull('image', FImage);
  AssertEquals('ColorDepth', 32, FImage.ColorDepth);
  AssertEquals('ImageDataSize', FImage.Width * FImage.Height * 4, FImage.ImageDataSize);
  AssertFalse('Masked', FImage.Masked);
end;

procedure TTestImgFmtBMP.CheckPixel(x, y: integer; AExpected: LongWord);
begin
  AssertEquals(Format('pixel (%d,%d)', [x, y]), HexStr(AExpected, 8),
    HexStr(LongWord(FImage.Colors[x, y]), 8));
end;

procedure TTestImgFmtBMP.Test1BitIsLoadedAs32Bit;
begin
  WriteWinHeader(10, 2, 1, 2, 8);
  WriteBytes([$10, $20, $F0, 0,  $FF, $FF, $FF, 0]);  // blue, green, red, reserved
  WriteBytes([%10000001, %01000000, 0, 0]);  // bottom line
  WriteBytes([%01111111, %10000000, 0, 0]);  // top line
  Load;
  CheckPixel(0, 0, $FFF02010);
  CheckPixel(1, 0, $FFFFFFFF);
  CheckPixel(8, 0, $FFFFFFFF);
  CheckPixel(9, 0, $FFF02010);
  CheckPixel(0, 1, $FFFFFFFF);
  CheckPixel(1, 1, $FFF02010);
  CheckPixel(7, 1, $FFFFFFFF);
  CheckPixel(8, 1, $FFF02010);
  CheckPixel(9, 1, $FFFFFFFF);
end;

procedure TTestImgFmtBMP.Test1BitWiderThan32Pixels;
begin
  WriteWinHeader(33, 2, 1, 2, 16);
  WriteBytes([0, 0, 0, 0,  $FF, $FF, $FF, 0]);
  WriteBytes([0, 0, 0, 1,  0, 0, 0, 0]);
  WriteBytes([0, 0, 0, 0,  $80, 0, 0, 0]);
  Load;
  CheckPixel(31, 0, $FF000000);
  CheckPixel(32, 0, $FFFFFFFF);
  CheckPixel(31, 1, $FFFFFFFF);
  CheckPixel(32, 1, $FF000000);
end;

procedure TTestImgFmtBMP.Test1BitWithLongHeader;
begin
  { the palette comes after the header, whatever its size (BITMAPV5HEADER) }
  WriteWinHeader(8, 1, 1, 2, 4, 124);
  WriteBytes([$10, $20, $F0, 0,  $40, $80, $C0, 0]);
  WriteBytes([%01000000, 0, 0, 0]);
  Load;
  CheckPixel(0, 0, $FFF02010);
  CheckPixel(1, 0, $FFC08040);
end;

procedure TTestImgFmtBMP.Test1BitOS2;
begin
  WriteOS2Header(9, 2, 1, 2, 8);
  WriteBytes([$10, $20, $F0,  $40, $80, $C0]);
  WriteBytes([0, $80, 0, 0]);
  WriteBytes([$80, 0, 0, 0]);
  Load;
  CheckPixel(0, 0, $FFC08040);
  CheckPixel(8, 0, $FFF02010);
  CheckPixel(0, 1, $FFF02010);
  CheckPixel(8, 1, $FFC08040);
end;

procedure TTestImgFmtBMP.Test4BitPaletteIsOpaque;
var
  i: integer;
begin
  WriteWinHeader(3, 1, 4, 16, 4);
  for i := 0 to 15 do
    WriteBytes([i, i * 2, i * 3, 0]);
  WriteBytes([$1F, $20, 0, 0]);
  Load;
  CheckPixel(0, 0, $FF030201);
  CheckPixel(1, 0, $FF2D1E0F);
  CheckPixel(2, 0, $FF060402);
end;

procedure TTestImgFmtBMP.Test8BitPaletteIsOpaque;
var
  i: integer;
begin
  WriteWinHeader(2, 1, 8, 256, 4);
  for i := 0 to 255 do
    WriteBytes([i, 255 - i, 7, 0]);
  WriteBytes([5, 250, 0, 0]);
  Load;
  CheckPixel(0, 0, $FF07FA05);
  CheckPixel(1, 0, $FF0705FA);
end;

initialization
  RegisterTest(TTestImgFmtBMP);

end.

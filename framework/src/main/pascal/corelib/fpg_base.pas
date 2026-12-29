{
    fpGUI  -  Free Pascal GUI Toolkit

    Copyright (c) 2006-2026 See the file AUTHORS.txt, included in this
    distribution, for details of the copyright.

    See the file COPYING.modifiedLGPL, included in this distribution,
    for details about redistributing fpGUI.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

    Description:
      The Big Bang starts here!  The starting unit for fpGUI.
}

unit fpg_base;

{$I fpg_defines.inc}

interface

uses
  Classes,
  SysUtils,
  fpg_impl,
  syncobjs, // TCriticalSection usage
  variants,
  fgl,
  contnrs,
  fpg_cmdlineparams,
  fpg_wakeChannel;

type
  TfpgCoord       = integer;     // we might use floating point coordinates in the future...
  TfpgColor       = type longword;    // Always in AARRGGBB (Alpha, Red, Green, Blue) format!!
  TfpgString      = type AnsiString;

  // 1. Define the specific string length first
  ShortString4 = String[4];
  // 2. Now use that named type for your alias
  TfpgChar        = type ShortString4;

  PPoint = ^TPoint;

  TRGBTriple = packed record
    Red: byte;
    Green: byte;
    Blue: byte;
    Alpha: byte;
  end;

  TWindowType = (wtChild, wtWindow, wtModalForm, wtPopup);

  TWindowAttribute = (waSizeable, waAutoPos, waStayOnTop,
      waFullScreen, waBorderless, waUnblockableMessages, waX11SkipWMHints,
      waSystemStayOnTop);
  TWindowAttributes = set of TWindowAttribute;

  TfpgWindowAttributeChanged = procedure(Sender: TObject; ChangedAttributes: TWindowAttributes) of object;

  TfpgWindowState = (wsNormal, wsMinimized, wsMaximized);

  TMouseCursor = (mcDefault, mcArrow, mcCross, mcIBeam, mcSizeEW, mcSizeNS,
      mcSizeNWSE, mcSizeNESW, mcSizeSWNE, mcSizeSENW, mcMove, mcHourGlass,
      mcHand, mcDrag, mcNoDrop, mcNone);

  TGradientDirection = (gdVertical,     // Fill vertical
                        gdHorizontal);  // Fill Horizontal

  TClipboardKeyType = (ckNone, ckCopy, ckPaste, ckCut);

  // If you have to convert this to an Integer, mrNone = 0 etc.
  TfpgModalResult = (mrNone, mrOK, mrCancel, mrYes, mrNo, mrAbort, mrRetry,
      mrIgnore, mrAll, mrNoToAll, mrYesToAll, mrHelp);

  TfpgDropAction = (daIgnore, daCopy, daMove, daLink, daAsk);
  TfpgDropActions = set of TfpgDropAction;

  TfpgEditBorderStyle = (ebsNone, ebsDefault, ebsSingle);

  TfpgTabStyle    = (tsTabs, tsButtons, tsFlatButtons);
  TfpgTabPosition = (tpTop, tpBottom, tpLeft, tpRight, tpNone);

  // in case we wanted to trap any fpGUI specific exceptions
  EfpGUIException = class(Exception);

  // For providing user feedback. No need to display backtrace information
  EfpGUIUserFeedbackException = class(EfpGUIException);

  TfpgTextEncoding = (encUTF8, encCP437, encCP850, encCP866, encCP1250, encIBMGraph);

  TfpgFontAttribute = (fpgFontBold, fpgFontItalic, fpgFontUnderline);
  TfpgFontAttributes = set of TfpgFontAttribute;


const
  MOUSE_LEFT       = 1;
  MOUSE_RIGHT      = 3;
  MOUSE_MIDDLE     = 2;

  // Platform independent messages used by fpGUI (TfpgWidget)
  FPGM_PAINT       = 1;
  FPGM_ACTIVATE    = 2;
  FPGM_DEACTIVATE  = 3;
  FPGM_KEYPRESS    = 4;
  FPGM_KEYRELEASE  = 5;
  FPGM_KEYCHAR     = 6;
  FPGM_MOUSEDOWN   = 7;
  FPGM_MOUSEUP     = 8;
  FPGM_MOUSEMOVE   = 9;
  FPGM_DOUBLECLICK = 10;
  FPGM_MOUSEENTER  = 11;
  FPGM_MOUSEEXIT   = 12;
  FPGM_CLOSE       = 13;
  FPGM_SCROLL      = 14;
  FPGM_RESIZE      = 15;
  FPGM_MOVE        = 16;
  FPGM_POPUPCLOSE  = 17;
  FPGM_HINTTIMER   = 18;
  FPGM_FREEME      = 19;
  FPGM_DROPENTER   = 20;
  FPGM_DROPEXIT    = 21;
  FPGM_DROPMOVE    = 22;
  FPGM_DROPDROP    = 23;
  FPGM_HSCROLL     = 24;
  FPGM_ABOUT       = 25;
  FPGM_WINDOW_ALLOCATED = 26;
  FPGM_USER        = 50000;
  FPGM_KILLME      = MaxInt;

  // The special keys, based on the well-known keyboard scan codes
  {$I keys.inc}


var
  {$IFDEF WINDOWS}
  FPG_DEFAULT_FONT_DESC: string = 'Arial-8:antialias=true';
  FPG_DEFAULT_SANS: string = 'Arial';
  FPG_DEFAULT_FIXED: string = 'Courier New';
  FPG_DEFAULT_FIXED_FONT_DESC: string = 'Courier New-10';
  {$ENDIF}
  {$IF DEFINED(DARWIN)}
  { Shipped with every macOS as single-face .ttf files in
    /System/Library/Fonts/Supplemental/ (the font cache skips .ttc collections) }
  FPG_DEFAULT_FONT_DESC: string = 'Arial-10:antialias=true';
  FPG_DEFAULT_SANS: string = 'Arial';
  FPG_DEFAULT_FIXED: string = 'Courier New';
  FPG_DEFAULT_FIXED_FONT_DESC: string = 'Courier New-10';
  {$ELSEIF DEFINED(UNIX)}
  FPG_DEFAULT_FONT_DESC: string = 'Liberation Sans-10:antialias=true';
  FPG_DEFAULT_SANS: string = 'Liberation Sans';
  FPG_DEFAULT_FIXED: string = 'Liberation Mono';
  FPG_DEFAULT_FIXED_FONT_DESC: string = 'Liberation Mono-10';
  {$IFEND}

const
  UserNamedColorStart   = 128;
  {$I predefinedcolors.inc}

type
  // forward declarations
  TfpgDropBase = class;
  TfpgWindowBase = class;
  TfpgCanvasBase = class;
  TfpgWidgetBase = class;


  TfpgPoint = object  // not class for static allocations
    X: integer;
    Y: integer;
    procedure SetPoint(AX, AY: integer);
    function  ManhattanLength: integer;      { See URL for explanation http://en.wikipedia.org/wiki/Taxicab_geometry }
    function  ManhattanLength(const PointB: TfpgPoint): integer;
  end;


  TfpgRect = object  // not class for static allocations
    Top: TfpgCoord;
    Left: TfpgCoord;
    Width: TfpgCoord;
    Height: TfpgCoord;
    procedure SetRect(const aleft, atop, awidth, aheight: TfpgCoord);
    function  Bottom: TfpgCoord;
    function  Right: TfpgCoord;
    procedure SetBottom(Value: TfpgCoord);
    procedure SetRight(Value: TfpgCoord);
    function  CenterPoint: TPoint;
    function  CopyRect(out Dest: TfpgRect): Boolean;
    function  InflateRect(const dx: Integer; const dy: Integer): Boolean;
    function  IntersectRect(out ARect: TfpgRect; const r2: TfpgRect): Boolean;
    function  IsRectEmpty: Boolean;
    function  IsUnassigned: Boolean;
    function  ContainsPoint(APoint: TfpgPoint): Boolean;
    function  OffsetRect(const dx: Integer; const dy: Integer): Boolean;
    function  PointInRect(const APoint: TPoint): Boolean;
    function  UnionRect(out ARect: TfpgRect; const r2: TfpgRect): Boolean;
    procedure Clear;
    function  ToString: TfpgString;
  end;
  PfpgRect = ^TfpgRect;


  TfpgSize = object  // not class for static allocations
    W: integer;
    H: integer;
    procedure SetSize(AWidth, AHeight: integer);
  end;


  TfpgMsgParmMouse = record
    x: TfpgCoord;
    y: TfpgCoord;
    Buttons: word;
    shiftstate: TShiftState;
    delta: Integer;
    timestamp: TDateTime;  // for future use
  end;


  TfpgMsgParmKeyboard = record
    keycode: word;
    keychar: TfpgChar;
    shiftstate: TShiftState;
  end;


  TfpgMsgParmDrop = record
    x: TfpgCoord;
    y: TfpgCoord;
    Drop: TfpgDropBase;
  end;


  TfpgMsgParmUser = record
    Param1: PtrInt;
    Param2: PtrInt;
    Param3: PtrInt;
  end;


  TfpgMessageParams = record
    case integer of
      0: (mouse: TfpgMsgParmMouse);
      1: (keyboard: TfpgMsgParmKeyboard);
      2: (rect: TfpgRect);
      3: (drop: TfpgMsgParmDrop);
      4: (user: TfpgMsgParmUser);
  end;


  TfpgMessageRec = record
    MsgCode: integer;
    Sender: TObject;
    Dest: TObject;
    Params: TfpgMessageParams;
    Stop: Boolean;
  end;
  PfpgMessageRec = ^TfpgMessageRec;


  TfpgMoveEventRec = record
    Sender: TObject;
    x: TfpgCoord;
    y: TfpgCoord;
  end;


  TfpgLineStyle = (lsSolid, lsDash, lsDot, lsDashDot, lsDashDotDot);


  TfpgImageBase = class(TObject)
  private
    function    GetColor(x, y: TfpgCoord): TfpgColor;
    procedure   SetColor(x, y: TfpgCoord; const AValue: TfpgColor);
  protected
    FWidth: integer;
    FHeight: integer;
    FColorDepth: integer;
    FMasked: boolean;
    FImageData: pointer;
    FImageDataSize: integer;
    FMaskData: pointer;
    FMaskDataSize: integer;
    FMaskPoint: TPoint;
    procedure   DoFreeImage; virtual; abstract;
    procedure   DoInitImage(acolordepth, awidth, aheight: integer; aimgdata: Pointer); virtual; abstract;
    procedure   DoInitImageMask(awidth, aheight: integer; aimgdata: Pointer); virtual; abstract;
  public
    constructor Create;
    destructor  Destroy; override;
    procedure   Invert(IncludeMask: Boolean = False);
    procedure   FreeImage;
    procedure   AllocateImage(acolordepth, awidth, aheight: integer);
    procedure   AllocateMask;
    procedure   CreateMaskFromSample(x, y: TfpgCoord);
    { Must always be called AFTER you populated the ImageData array. Then only does it allocate OS resources. }
    procedure   UpdateImage;
    { Internal representation of color data is always ARGB }
    property    ImageData: pointer read FImageData;
    property    ImageDataSize: integer read FImageDataSize;
    property    MaskData: pointer read FMaskData;
    property    MaskDataSize: integer read FMaskDataSize;
    property    Width: integer read FWidth;
    property    Height: integer read FHeight;
    property    ColorDepth: integer read FColorDepth;
    property    Masked: boolean read FMasked;
    property    MaskPoint: TPoint read FMaskPoint;
    property    Colors[x, y: TfpgCoord]: TfpgColor read GetColor write SetColor;
  end;


{ Font engine abstraction for metric calculations }
  IFontEngine = interface
    ['{8A3F5F01-7B4E-4C2A-9D6F-E5C8A7B3F2D1}']
    function GetTextWidth(const AText: string): integer;
    function GetAscent: integer;
    function GetDescent: integer;
    function GetHeight: integer;
    function GetCanvasRef: TObject;
  end;

  { Interface for layout managers to apply calculated positions/sizes }
  ILayoutTarget = interface
    ['{2F8E4A3B-6D1C-4E7F-9A2B-5C3D8E1F4A6B}']
    procedure MoveAndResize(ALeft, ATop, AWidth, AHeight: TfpgCoord);
  end;

  TfpgFontResourceBase = class(TInterfacedObject, IFontEngine)
  protected
    FFontDesc: string;
  public
    constructor Create(const afontdesc: string); virtual;
    destructor  Destroy; override;
    // IFontEngine implementation (methods already exist!)
    function    GetAscent: integer; virtual; abstract;
    function    GetDescent: integer; virtual; abstract;
    function    GetHeight: integer; virtual; abstract;
    function    GetTextWidth(const txt: string): integer; virtual; abstract;
    function    GetCanvasRef: TObject; virtual;
    // IFontEngine end
    function    HandleIsValid: boolean; virtual; abstract;
    { Render AText into an BGRA pixel buffer — used by the hybrid canvas
      (AggCanvas). AX, AY define the baseline position (caller has already
      added GetAscent to the top-of-line Y). Clip rect is in buffer pixels.
      Non-hybrid-canvas font resources inherit the default no-op. }
    procedure   DrawTextToBuffer(ABuf: PByte; AStride, ABufW, ABufH,
                  AX, AY: Integer; const AText: string; AColor: TfpgColor;
                  AClipX1, AClipY1, AClipX2, AClipY2: Integer); virtual;
    { A variant of this font rasterised AScale times larger, used to draw
      text into HiDPI (Retina) pixel buffers while layout keeps using this
      resource's logical metrics. Owned by this resource. The default
      returns Self (no scaled rendering support). }
    function    GetScaledResource(AScale: Integer): TfpgFontResourceBase; virtual;
    property    FontDesc: string read FFontDesc;
  end;


  { Buffer management abstraction for hybrid canvas architecture.
    Handles platform-specific pixel buffer allocation, screen flushing
    (XPutImage on X11, BitBlt on Windows), and cleanup. }
  IBufferManager = interface
    ['{D7E8F9A0-1B2C-3D4E-5F6A-7B8C9D0E1F2A}']
    procedure AttachWindow(AWindow: TfpgWindowBase);
    procedure DetachWindow;
    procedure AllocateBuffer(AWidth, AHeight: Integer;
      out AData: Pointer; out AStride: Integer);
    function BufferAllocated: Boolean;
    procedure FreeBuffer;
    procedure PutBufferToScreen(x, y, w, h: TfpgCoord);
    procedure RestoreFromBuffer(const ARect: TfpgRect);
  end;


  { Represents font properties without rendering engine dependency }
  TfpgFontDefinition = class(TObject)
  private
    FFontDesc: string;
    FFaceName: string;
    FSize: integer;
    FAttributes: TfpgFontAttributes;
    FAntiAliased: boolean;
    procedure ParseFontDesc;
    procedure BuildNormalizedFontDesc;
    function NormalizeFaceName(const AFaceName: string): string;
  public
    constructor Create(const AFontDesc: string);
    property FontDesc: string read FFontDesc;
    property FaceName: string read FFaceName;
    property Size: integer read FSize;
    property Attributes: TfpgFontAttributes read FAttributes;
    property AntiAliased: boolean read FAntiAliased;
  end;



  TfpgCustomInterpolation = class(TObject)
  private
    FCanvas: TfpgCanvasBase;
    FImage: TfpgImageBase;
  protected
    procedure   Initialize(AImage: TfpgImageBase; ACanvas: TfpgCanvasBase); virtual;
    procedure   Execute(x, y, w, h: integer); virtual; abstract;
  public
    property    Canvas: TfpgCanvasBase read FCanvas;
    property    Image: TfpgImageBase read FImage;
  end;


  TfpgBaseInterpolation = class(TfpgCustomInterpolation)
  private
    xfactor: double;
    yfactor: double;
    xsupport: double;
    ysupport: double;
    procedure   Resample(ASrc, ADest: PLongWord; ACount, ASrcStep, ASrcCount, ADestStep,
                    ALines, ASrcLineStep, ADestLineStep: integer; AFactor, ASupport: double);
  protected
    procedure   Execute(x, y, w, h: integer); override;
    function    Filter(x : double): double; virtual; abstract;
    function    MaxSupport: double; virtual; abstract;
  end;


  TfpgMitchelInterpolation = class(TfpgBaseInterpolation)
  protected
    function    Filter(x: double): double; override;
    function    MaxSupport: double; override;
  end;


  TfpgCanvasBase = class(TObject)
  private
    FInterpolation: TfpgCustomInterpolation;
    procedure SetInterpolation(const AValue: TfpgCustomInterpolation);
  protected
    FBeginDrawCount: integer;
    FWidget: TfpgWidgetBase;
    FColor: TfpgColor;
    FTextColor: TfpgColor;
    FLineWidth: integer;
    FLineStyle: TfpgLineStyle;
    FFont: TfpgFontResourceBase;
    FOwnedFont: TfpgFontResourceBase;
    FDeltaX,
    FDeltaY: TfpgCoord; // offset used when painting 'alien' widgets
    FCanvasTarget: TfpgCanvasBase;
    FPutBufferQueue: TFPList;
    function    GetWidgetWindowRect: TfpgRect; // returns parent's intersected rect
    function    WeAreTopLevelCanvas: Boolean; // if this canvas is the canvas of the toplevel native surface
    procedure   AddPutBufferItem(ARect: TfpgRect);
    function    GetPutBufferItem: PfpgRect; // removes item when called
    procedure   DoGetWinRect(out r: TfpgRect); virtual;
    procedure   DoSetFontRes(fntres: TfpgFontResourceBase); virtual; abstract;
    { Configure font's engine based on canvas type - REMOVED: No longer needed }

    procedure   DoSetTextColor(cl: TfpgColor); virtual; abstract;
    procedure   DoSetColor(cl: TfpgColor); virtual; abstract;
    procedure   DoSetLineStyle(awidth: integer; astyle: TfpgLineStyle); virtual; abstract;
    procedure   DoFillRectangle(x, y, w, h: TfpgCoord); virtual; abstract;
    procedure   DoXORFillRectangle(col: TfpgColor; x, y, w, h: TfpgCoord); virtual; abstract;
    procedure   DoFillTriangle(x1, y1, x2, y2, x3, y3: TfpgCoord); virtual; abstract;
    procedure   DoDrawRectangle(x, y, w, h: TfpgCoord); virtual; abstract;
    procedure   DoDrawLine(x1, y1, x2, y2: TfpgCoord); virtual; abstract;
    procedure   DoDrawImagePart(x, y: TfpgCoord; img: TfpgImageBase; xi, yi, w, h: integer); virtual; abstract;
    { Direct opaque blit of image pixels into the canvas, ignoring any
      mask/alpha and bypassing the transparency rasteriser. The default
      implementation simply forwards to DoDrawImagePart so every backend
      renders correctly; backends with a pixel buffer (e.g. THybridCanvas)
      override it with a fast straight copy. }
    procedure   DoBlitImagePart(x, y: TfpgCoord; img: TfpgImageBase; xi, yi, w, h: integer); virtual;
    { Blends an image that StretchDraw has already scaled to its final size in
      logical units. The image is not filtered again, whatever the backing
      scale is. The default implementation forwards to DoDrawImagePart. }
    procedure   DoDrawStretchedImage(x, y: TfpgCoord; img: TfpgImageBase); virtual;
    procedure   DoDrawString(x, y: TfpgCoord; const txt: string); virtual; abstract;
    procedure   DoSetClipRect(const ARect: TfpgRect); virtual; abstract;
    function    DoGetClipRect: TfpgRect; virtual; abstract;
    procedure   DoAddClipRect(const ARect: TfpgRect); virtual; abstract;
    procedure   DoClearClipRect; virtual; abstract;
    procedure   DoBeginDraw(awidget: TfpgWidgetBase; CanvasTarget: TfpgCanvasBase); virtual; abstract;
    procedure   DoPutBufferToScreen(x, y, w, h: TfpgCoord); virtual; abstract;
    procedure   DoEndDraw; virtual; abstract;
    function    GetPixel(X, Y: integer): TfpgColor; virtual; abstract;
    procedure   SetPixel(X, Y: integer; const AValue: TfpgColor); virtual; abstract;
    procedure   DoDrawArc(x, y, w, h: TfpgCoord; a1, a2: double); virtual; abstract;
    procedure   DoFillArc(x, y, w, h: TfpgCoord; a1, a2: double); virtual; abstract;
    procedure   DoDrawPolygon(const Points: array of TPoint); virtual; abstract;
    function    GetBufferAllocated: Boolean; virtual; abstract;
    procedure   DoAllocateBuffer; virtual; abstract;
    { Blit the off-screen buffer directly to the OS window for the given rect,
      bypassing the paint message queue. Called by RestoreFromBuffer.
      The default implementation is a no-op; backends override as needed. }
    procedure   DoRestoreFromBuffer(const ARect: TfpgRect); virtual;
  public
    constructor Create(awidget: TfpgWidgetBase); virtual;
    destructor  Destroy; override;
    procedure   DrawRectangle(x, y, w, h: TfpgCoord); overload;
    procedure   DrawRectangle(r: TfpgRect); overload;
    procedure   DrawLine(x1, y1, x2, y2: TfpgCoord);
    procedure   DrawLineClipped(var x1, y1, x2, y2: TfpgCoord; const AClipRect: TfpgRect);
    procedure   ClipLine(var x1, y1, x2, y2: TfpgCoord; const AClipRect: TfpgRect; out FallsOutsideRegion: Boolean);
    procedure   DrawImage(x, y: TfpgCoord; img: TfpgImageBase);
    procedure   DrawImagePart(x, y: TfpgCoord; img: TfpgImageBase; xi, yi, w, h: integer);
    procedure   BlitImage(x, y: TfpgCoord; img: TfpgImageBase);
    procedure   BlitImagePart(x, y: TfpgCoord; img: TfpgImageBase; xi, yi, w, h: integer);
    procedure   DrawArc(x, y, w, h: TfpgCoord; a1, a2: double);
    procedure   DrawPolygon(const Points: array of TPoint);
    procedure   DrawPolyLine(const Points: array of TPoint);
    procedure   StretchDraw (x, y, w, h: TfpgCoord; ASource: TfpgImageBase);
    procedure   CopyRect(ADest_x, ADest_y: TfpgCoord; ASrcCanvas: TfpgCanvasBase; var ASrcRect: TfpgRect); virtual;
    // x,y is the top/left corner of where the text output will start.
    procedure   DrawString(x, y: TfpgCoord; const txt: string);
    procedure   FillRectangle(x, y, w, h: TfpgCoord); overload;
    procedure   FillRectangle(r: TfpgRect); overload;
    procedure   FillTriangle(x1, y1, x2, y2, x3, y3: TfpgCoord);
    procedure   FillArc(x, y, w, h: TfpgCoord; a1, a2: double);
    procedure   GradientFill(ARect: TfpgRect; AStart, AStop: TfpgColor; ADirection: TGradientDirection); virtual;
    procedure   XORFillRectangle(col: TfpgColor; x, y, w, h: TfpgCoord); overload;
    procedure   XORFillRectangle(col: TfpgColor; r: TfpgRect); overload;
    procedure   SetClipRect(const ARect: TfpgRect);
    function    GetClipRect: TfpgRect;
    function    GetLineWidth: integer;
    procedure   AddClipRect(const ARect: TfpgRect);
    procedure   ClearClipRect;
    procedure   Clear(AColor: TfpgColor);
    procedure   GetWinRect(out r: TfpgRect);
    procedure   SetColor(AColor: TfpgColor);
    procedure   SetTextColor(AColor: TfpgColor);
    procedure   SetLineStyle(AWidth: integer; AStyle: TfpgLineStyle);

    procedure   SetFont(AFont: TfpgFontResourceBase); overload;  // Direct font resource
    { NEW: Convenience method to set font from definition }
    procedure   SetFontDefinition(AFontDef: TfpgFontDefinition);
    procedure   BeginDraw; overload;
    procedure   BeginDraw(CanvasTarget: TfpgCanvasBase; XDelta, YDelta: Integer); overload;
    procedure   EndDraw(x, y, w, h: TfpgCoord); overload;
    procedure   EndDraw(ARect: TfpgRect); overload;
    procedure   EndDraw; overload;
    procedure   FreeResources;
    { Blit ARect from the off-screen buffer directly to the OS window without
      going through the paint message queue. Returns True if the buffer was
      available and the blit was performed; False if no buffer exists yet (e.g.
      before the first paint), in which case the caller should fall back to
      InvalidateRect to trigger a full repaint. }
    function    RestoreFromBuffer(const ARect: TfpgRect): Boolean;
    property    Color: TfpgColor read FColor write SetColor;
    property    TextColor: TfpgColor read FTextColor write SetTextColor;
    property    Font: TfpgFontResourceBase read FFont;
    property    Pixels[X, Y: integer]: TfpgColor read GetPixel write SetPixel;
    property    InterpolationFilter: TfpgCustomInterpolation read FInterpolation write SetInterpolation;
    property    LineStyle: TfpgLineStyle read FLineStyle;
    property    Widget: TfpgWidgetBase read FWidget;
  end;

  TfpgCanvasBaseClass = class of TfpgCanvasBase;


  TfpgComponent = class(TComponent)
  private
    FTagPointer: Pointer;
    FHelpContext: THelpContext;
    FHelpKeyword: TfpgString;
    FHelpType: THelpType;
  protected
    procedure   SetHelpContext(const AValue: THelpContext); virtual;
    procedure   SetHelpKeyword(const AValue: TfpgString); virtual;
  public
    constructor Create(AOwner: TComponent); override;
    property    TagPointer: Pointer read FTagPointer write FTagPointer; deprecated 'TComponent''s Tag is now PtrInt to support 64-bit';
  published
    property    HelpContext: THelpContext read FHelpContext write SetHelpContext default 0;
    property    HelpKeyword: TfpgString read FHelpKeyword write SetHelpKeyword;
    property    HelpType: THelpType read FHelpType write FHelpType default htKeyword;
  end;


  TfpgWidgetDirtyFlag = (wdfPosition, wdfSize, wdfConstraints, wdfMouseCursor);
  TfpgWidgetDirtyFlags = set of TfpgWidgetDirtyFlag;


  TfpgWidgetBase = class(TfpgComponent)
  private
    FHasOwnWindow: Boolean;
    FFont: TfpgFontResourceBase;
    function    GetWindowAllocated: Boolean;
    function    GetFontDesc: string;
    procedure   SetMinHeight(AValue: TfpgCoord);
    procedure   SetMinWidth(AValue: TfpgCoord);
    procedure   SetMouseCursor(const AValue: TMouseCursor);
    function    ConstraintWidth(NewWidth: TfpgCoord): TfpgCoord;
    function    ConstraintHeight(NewHeight: TfpgCoord): TfpgCoord;
    function    GetWidth: TfpgCoord;
    function    GetHeight: TfpgCoord;
    function    GetActualSize: TfpgSize;
    function    GetPreferredSize: TfpgSize;
    procedure   SetPreferredSize(const AValue: TfpgSize);
  protected
    FParent: TfpgWidgetBase;
    FMouseCursor: TMouseCursor;
    FTop: TfpgCoord;
    FLeft: TfpgCoord;
    FWidth: TfpgCoord;
    FHeight: TfpgCoord;
    FPrevTop: TfpgCoord;
    FPrevLeft: TfpgCoord;
    FPrevWidth: TfpgCoord;
    FPrevHeight: TfpgCoord;
    FMinWidth: TfpgCoord;
    FMinHeight: TfpgCoord;
    FMaxHeight: TfpgCoord;
    FMaxWidth: TfpgCoord;
    FPreferredSize: TfpgSize;
    FCanvas: TfpgCanvasBase;
    FDirtyFlags: TfpgWidgetDirtyFlags;
    FOnDragStartDetected: TNotifyEvent;
    FDragActive: boolean;
    FWindow: TfpgWindowBase;
    FVisible: boolean;
    procedure   SetFontDesc(const AValue: string); virtual;
    procedure   SetVisible(const AValue: boolean); virtual;
    function    GetWindow: TfpgWindowBase; virtual;
    // TODO: Maybe rename this to DoAllocateNativeWindow() or DoCreateNativeWindow() - it will be more accurate
    procedure   DoAllocateWindowHandle; virtual; abstract;
    procedure   DoUpdatePosition; virtual; abstract;
    procedure   DoCalculatePreferredSize(var ASize: TfpgSize); virtual;
    procedure   DoPreferredSizeChanged; virtual;
    //procedure   DoSetMouseCursor; virtual; abstract;
    procedure   DoDragStartDetected; virtual;
    procedure   AddChild(AChild: TfpgWidgetBase);
    procedure   RemoveChild(AChild: TfpgWidgetBase);
    procedure   SetParent(const AValue: TfpgWidgetBase); virtual;
    function    GetParent: TfpgWidgetBase; virtual;
    function    GetCanvas: TfpgCanvasBase; virtual;
    procedure   SetTop(const AValue: TfpgCoord);
    procedure   SetLeft(const AValue: TfpgCoord);
    procedure   SetHeight(const AValue: TfpgCoord);
    procedure   SetWidth(const AValue: TfpgCoord);
    procedure   SetHasOwnWindow(AValue: Boolean); virtual;
    procedure   HandleMove(x, y: TfpgCoord); virtual;
    procedure   HandleResize(AWidth, AHeight: TfpgCoord); virtual;
    procedure   MoveWidget(const x: TfpgCoord; const y: TfpgCoord);
    procedure   MoveAndResize(ALeft, ATop, AWidth, AHeight: TfpgCoord);
    property    OnDragStartDetected: TNotifyEvent read FOnDragStartDetected write FOnDragStartDetected;
  public
    // The standard constructor.
    constructor Create(AOwner: TComponent); override;
    destructor  Destroy; override;
    procedure   AfterConstruction; override;
    // general properties and functions
    function    Right: TfpgCoord;
    function    Bottom: TfpgCoord;
    procedure   UpdatePosition;
    procedure   UpdateWindowPosition; deprecated 'use UpdatePosition';
    procedure   SetPosition(ALeft, ATop, AWidth, AHeight: TfpgCoord); virtual; deprecated 'Use Left, Top, Width, Height properties instead';
    function    ScreenToWidget(const AScreenPos: TPoint): TPoint;
    function    WidgetToScreen(ASource: TfpgWidgetBase; const AScreenPos: TPoint): TPoint;
    procedure   WidgetToWindow(var AX, AY: TfpgCoord);
    procedure   WidgetToParent(var AX, AY: TfpgCoord);
    procedure   ParentToWidget(var AX, AY: TfpgCoord);
    function    WidgetBoundsInWindow: TfpgRect;
    procedure   WindowToWidget(var AX, AY: TfpgCoord);
    property    WindowAllocated: Boolean read GetWindowAllocated;
    property    HasOwnWindow: Boolean read FHasOwnWindow write SetHasOwnWindow;
    function    HasParent: Boolean; override;
    function    GetClientRect: TfpgRect; virtual;
    function    GetBoundsRect: TfpgRect; virtual;
    procedure   CaptureMouse; virtual;
    procedure   ReleaseMouse; virtual;
    procedure   BringToFront; virtual;
    property    Left: TfpgCoord read FLeft write SetLeft;
    property    Top: TfpgCoord read FTop write SetTop;
    property    Width: TfpgCoord read GetWidth write SetWidth;
    property    Height: TfpgCoord read GetHeight write SetHeight;
    property    MinWidth: TfpgCoord read FMinWidth write SetMinWidth;
    property    MinHeight: TfpgCoord read FMinHeight write SetMinHeight;
    property    MaxWidth: TfpgCoord read FMaxWidth write FMaxWidth default 0;
    property    MaxHeight: TfpgCoord read FMaxHeight write FMaxHeight default 0;
    property    PreferredSize: TfpgSize read GetPreferredSize write SetPreferredSize;
    property    ActualWidth: TfpgCoord read FWidth;
    property    ActualHeight: TfpgCoord read FHeight;
    property    ActualSize: TfpgSize read GetActualSize;
    property    Canvas: TfpgCanvasBase read GetCanvas;
    property    Parent: TfpgWidgetBase read GetParent write SetParent;
    property    MouseCursor: TMouseCursor read FMouseCursor write SetMouseCursor;
    property    Visible: boolean read FVisible write SetVisible default True;
    property    Window: TfpgWindowBase read GetWindow;
    property    Font: TfpgFontResourceBase read FFont;
    property    FontDesc: string read GetFontDesc write SetFontDesc;
  end;


  TfpgWindowBase = class(TfpgComponent)
  private
    FPassiveMouseCapture: TfpgWidgetBase;
    FMouseCapture: TfpgWidgetBase;
    FCurrentWidget: TfpgWidgetBase;
    FMsg: PfpgMessageRec;
    FWindowOpacity: Single;
    FDropableWidgets: TFPList;
    LastMousePos: TfpgPoint; // point in the native window
    function    GetHeight: TfpgCoord;
    function    GetLeft: TfpgCoord;
    function    GetPrimaryWidget: TfpgWidgetBase;
    function    GetTop: TfpgCoord;
    function    GetWidget: TfpgWidgetBase;
    function    GetWidth: TfpgCoord;
    procedure   SetMouseCursor(const AValue: TMouseCursor);
    procedure   NotifyWidgetsWindowAllocated;
  protected
    FPosition,
    FNotifiedPosition: TfpgPoint;
    FSize,
    FNotifiedSize: TfpgSize;
    FMouseCursor: TMouseCursor;
    FWindowType: TWindowType;
    FWindowAttributes: TWindowAttributes;
    FMouseCursorIsDirty: Boolean;
    FWindowState: TfpgWindowState;
    function    HandleIsValid: boolean; virtual; abstract;
    procedure   DoUpdateWindowPosition; virtual; abstract;
    procedure   DoAllocateWindowHandle(AParent: TfpgWidgetBase); virtual; abstract;
    procedure   DoReleaseWindowHandle; virtual; abstract;
    procedure   DoRemoveWindowLookup; virtual; abstract;
    procedure   DoSetWindowAttributes(const AOldAtributes, ANewAttributes: TWindowAttributes; const AForceAll: Boolean); virtual; abstract;
    procedure   DoSetWindowVisible(const AValue: Boolean); virtual; abstract;
    procedure   DoMoveWindow(const x: TfpgCoord; const y: TfpgCoord); virtual; abstract;
    //procedure   DoSetWindowConstraints(AMinWidth, AMinHeight, AMaxWidth, AMaxHeight: TfpgCoord); virtual; abstract;
    function    DoWindowToScreen(ASource: TfpgWindowBase; const AScreenPos: TPoint): TPoint; virtual; abstract;
    procedure   DoSetWindowTitle(const ATitle: string); virtual; abstract;
    procedure   DoSetMouseCursor; virtual; abstract;
    procedure   DoDNDEnabled(const AValue: boolean); virtual; abstract;
    function    GetWindowState: TfpgWindowState; virtual;
    procedure   SetWindowState(const AValue: TfpgWindowState); virtual;
    procedure   SetWindowOpacity(AValue: Single); virtual;
    procedure   ReleaseWindowHandle;
    procedure   SetWindowTitle(const ATitle: string); virtual;
    procedure   SetWindowAttributes(const AAttributes: TWindowAttributes); virtual;
    // alien windows methods
    procedure   DispatchMouseEvent(AX, AY: TfpgCoord; var msg: TfpgMessageRec);
    procedure   DispatchKeyEvent(var msg: TfpgMessageRec);
    function    FindWidgetForMouseEvent(AWidget: TfpgWidgetBase; AX, AY: TfpgCoord; AInvalidWidget: TfpgWidgetBase = nil): TfpgWidgetBase;
    function    FindWidgetForKeyEvent: TfpgWidgetBase;
    procedure   SetCurrentWidget(AValue: TfpgWidgetBase);
    procedure   MsgResize(var msg: TfpgMessageRec); message FPGM_RESIZE;
  public
    // The standard constructor.
    constructor Create(AOwner: TComponent); override;
    destructor  Destroy; override;
    procedure   AfterConstruction; override;
    // Make some setup before the window shows. Invoked after the window is created.
    procedure   SetWindowParameters; virtual;
    // general properties and functions
    function    Right: TfpgCoord;
    function    Bottom: TfpgCoord;
    procedure   UpdateWindowPosition;
    procedure   UpdateWindowPosition(ALeft, ATop, AWidth, AHeight: Integer);

    procedure   MoveWindow(const x: TfpgCoord; const y: TfpgCoord);
    function    WindowToScreen(ASource: TfpgWindowBase; const AScreenPos: TPoint): TPoint;
    function    GetClientRect: TfpgRect; virtual;
    function    GetBoundsRect: TfpgRect; virtual;
    { Device pixels per logical unit for this window's backing store
      (2 on a Retina display). Coordinates stay in logical units; pixel
      buffer canvases render at this multiple. Default is 1. }
    function    BackingScale: Integer; virtual;
    procedure   ActivateWindow; virtual; abstract;
    procedure   CaptureMouse(AForWidget:TfpgWidgetBase); virtual; abstract;
    procedure   ReleaseMouse; virtual; abstract;
    procedure   BringToFront; virtual; abstract;
    procedure   SetFullscreen(AValue: Boolean); virtual;
    procedure   SetWindowVisible(AValue: Boolean);
    property    HasHandle: boolean read HandleIsValid;
    procedure   AllocateWindowHandle;
    procedure   DefaultHandler(var message); override;
    function    FindWidgetFromWindowPoint(AX, AY: TfpgCoord): TfpgWidgetBase;
    procedure   NotifyWidgetDestroying(AWidget: TfpgWidgetBase);
    procedure   AddDropableWidget(AWidget: TfpgWidgetBase);
    procedure   RemoveDropableWidget(AWidget: TfpgWidgetBase);
    property    MouseCapture: TfpgWidgetBase read FMouseCapture write FMouseCapture;
    property    CurrentWidget: TfpgWidgetBase read FCurrentWidget write SetCurrentWidget;
    property    WindowType: TWindowType read FWindowType write FWindowType;
    property    WindowAttributes: TWindowAttributes read FWindowAttributes write SetWindowAttributes;
    property    WindowTitle: string write SetWindowTitle;
    property    WindowState: TfpgWindowState read GetWindowState write SetWindowState default wsNormal;
    property    WindowOpacity: Single read FWindowOpacity write SetWindowOpacity default 1.0;
    property    Left: TfpgCoord read GetLeft;
    property    Top: TfpgCoord read GetTop;
    property    Width: TfpgCoord read GetWidth;
    property    Height: TfpgCoord read GetHeight;
    property    PrimaryWidget: TfpgWidgetBase read GetPrimaryWidget;
    property    MouseCursor: TMouseCursor read FMouseCursor write SetMouseCursor;
  end;


  TfpgClipboardBase = class(TObject)
  protected
    FClipboardWndHandle: TfpgWinHandle;
    function    DoGetText: TfpgString; virtual; abstract;
    procedure   DoSetText(const AValue: TfpgString); virtual; abstract;
    procedure   InitClipboard; virtual; abstract;
  public
    constructor Create; virtual;
    property    Text: TfpgString read DoGetText write DoSetText;
  end;


  { Per-screen geometry, work area and DPI information }
  TfpgScreenInfo = record
    Bounds   : TfpgRect;   // full monitor bounds (absolute screen coordinates, pixels)
    WorkArea : TfpgRect;   // usable area minus taskbar/panels
    Primary  : Boolean;
    DpiX     : Integer;    // horizontal DPI  (0 = unknown, use application default)
    DpiY     : Integer;    // vertical DPI
  end;


  TfpgApplicationBase = class(TfpgComponent, ICmdLineParams)
  private
    FMainForm: TfpgWidgetBase;
    FTerminated: boolean;
    FCritSect: TCriticalSection;
    FWakeChannel: IWakeChannel;
    FHelpKey: word;
    FHelpFile: TfpgString;
    FCmdLineParams: ICmdLineParams;
    FDesignedDPI: integer;
    function    GetForm(Index: Integer): TfpgWidgetBase;
    function    GetFormCount: integer;
    function    GetTopModalForm: TfpgWidgetBase;
    function    GetHelpFile: TfpgString;
    function    GetCmdLineParamsInterface: ICmdLineParams;
    property    CmdLineParams: ICmdLineParams read GetCmdLineParamsInterface implements ICmdLineParams;
  protected
    FOnIdle: TNotifyEvent;
    FIsInitialized: Boolean;
    FModalFormStack: TList;
    FSelection: TfpgClipboardBase;
    function    DoGetFontFaceList: TStringList; virtual; abstract;
    procedure   DoWaitWindowMessage(atimeoutms: integer); virtual; abstract;
    function    MessagesPending: boolean; virtual; abstract;
    function    GetHelpViewer: TfpgString; virtual;
    procedure   DoFlush; virtual; abstract;
    function    GetMonitorCount: Integer; virtual; abstract;
    function    GetMonitorInfo(AIndex: Integer): TfpgScreenInfo; virtual; abstract;
  public { METADATA }
    AppTitle: TfpgString;
    AppVersion: TfpgString;
    AppAuthor: TfpgString;
    AppCopyright: TfpgString;
    AppSiteName: TfpgString;    // The app's friendly site name to show in about
    AppSiteURL: TfpgString;     // The URL to launch if clicked.
    AppIcon: TfpgString;
  public
    constructor Create(const AParams: string); virtual; reintroduce;
    destructor  Destroy; override;
    function    GetFontFaceList: TStringList;
    procedure   PushModalForm(AForm: TfpgWidgetBase);
    procedure   PopModalForm;
    function    PrevModalForm: TfpgWindowBase;
    function    RemoveWindowFromModalStack(AForm: TfpgWidgetBase): Integer;
    procedure   CreateForm(InstanceClass: TComponentClass; out Reference);
    function    GetFormByClassName(const AClassName: string): TfpgWidgetBase;
    function    GetFormByName(const AName: string): TfpgWidgetBase;
    function    GetScreenWidth: TfpgCoord; virtual; abstract;
    function    GetScreenHeight: TfpgCoord; virtual; abstract;
    function    GetScreenPixelColor(APos: TPoint): TfpgColor; virtual; abstract;
    function    Screen_dpi_x: integer; virtual; abstract; deprecated 'Use fpgApplication.Desktop instead [2026-03-03]';
    function    Screen_dpi_y: integer; virtual; abstract; deprecated 'Use fpgApplication.Desktop instead [2026-03-03]';
    function    Screen_dpi: integer; virtual; abstract;
    procedure   Terminate;
    procedure   Lock;
    procedure   Unlock;
    { Thread-safe: wakes the main thread's event loop from any thread.
      Worker threads should call this after enqueuing work for the main
      thread (via fpgPostMessage, TThread.Queue, etc.) to ensure the
      event loop processes the work promptly instead of waiting for
      the next platform event or timer. }
    procedure   WakeMainThread;
    procedure   InvokeHelp;
    function    ContextHelp(const AHelpContext: THelpContext): Boolean;
    function    KeywordHelp(const AHelpKeyword: string): Boolean;
    property    DesignedDPI: integer read FDesignedDPI write FDesignedDPI default 96;
    property    FormCount: integer read GetFormCount;
    property    Forms[Index: Integer]: TfpgWidgetBase read GetForm;
    property    HelpContext;
    property    HelpFile: TfpgString read GetHelpFile write FHelpFile;
    property    HelpKey: word read FHelpKey write FHelpKey default keyF1;
    property    IsInitialized: boolean read FIsInitialized;
    property    TopModalForm: TfpgWidgetBase read GetTopModalForm;
    property    MainForm: TfpgWidgetBase read FMainForm write FMainForm;
    property    Terminated: boolean read FTerminated write FTerminated;
    property    OnIdle: TNotifyEvent read FOnIdle write FOnIdle;
    property    selection: TfpgClipboardBase read FSelection;
    property    WakeChannel: IWakeChannel read FWakeChannel write FWakeChannel;
  end;


  TFileEntryType = (etFile, etDir);
  TFileListSortOrder = (soNone, soFileName, soCSFileName, soFileExt, soSize, soTime);
  TFileModeString = string[9];
  TfpgSearchMode = (smAny, smFiles, smDirs);


  // A simple data object
  TFileEntry = class(TObject)
  private
    FEntryType: TFileEntryType;
    FExtension: string;
    FName: string;
    FModTime: TDateTime;
    FSize: int64;
    FIsLink: boolean;
    FLinkTarget: string;
    FIsExecutable: boolean;
    FModeString: TFileModeString;
    FOwner: TfpgString;
    FGroup: TfpgString;
    FAttrString: TFileModeString;
  public
    constructor Create;
    property    Name: string read FName write FName;
    property    Extension: string read FExtension write FExtension;
    property    Size: int64 read FSize write FSize;
    property    EntryType: TFileEntryType read FEntryType write FEntryType;
    property    IsLink: boolean read FIsLink write FIsLink;
    property    LinkTarget: string read FLinkTarget write FLinkTarget;
    property    IsExecutable: boolean read FIsExecutable write FIsExecutable;
    property    ModTime: TDateTime read FModTime write FModTime;
    property    Mode: TFileModeString read FModeString write FModeString;
    property    Owner: TfpgString read FOwner write FOwner;
    property    Group: TfpgString read FGroup write FGroup;
    property    Attributes: TFileModeString read FAttrString write FAttrString;
  end;


  TfpgFileListBase = class(TObject)
  private
    FEntries: TList;
    FDirectoryName: TfpgString;
    FFileMask: TfpgString;
    FSearchMode: TfpgSearchMode;
    FShowHidden: boolean;
    FCurrentSpecialDir: integer;
    procedure   AddEntry(sr: TSearchRec);
    function    GetEntry(i: integer): TFileEntry;
    function    HasAttrib(fileAttrib, testAttrib: Integer): Boolean;
  protected
    FSpecialDirs: TStringList;
    FHasFileMode: boolean;
    function    InitializeEntry(sr: TSearchRec): TFileEntry; virtual;
    procedure   PopulateSpecialDirs(const aDirectory: TfpgString); virtual;
  public
    constructor Create; virtual;
    destructor  Destroy; override;
    function    Count: integer;
    function    CurrentSpecialDir: integer;
    function    ReadDirectory(const aDirectory: TfpgString = ''): boolean;
    procedure   Clear;
    procedure   Sort(AOrder: TFileListSortOrder);
    property    DirectoryName: TfpgString read FDirectoryName;
    property    Entry[i: integer]: TFileEntry read GetEntry;
    property    FileMask: TfpgString read FFileMask write FFileMask;
    property    HasFileMode: boolean read FHasFileMode;
    property    SearchMode: TfpgSearchMode read FSearchMode write FSearchMode;
    property    ShowHidden: boolean read FShowHidden write FShowHidden;
    property    SpecialDirs: TStringList read FSpecialDirs;
  end;


  TfpgMimeDataItem = class(TObject)
  public
    format: TfpgString;   { mime string type }
    data: Variant;
    constructor Create(const AFormat: TfpgString; const AData: variant); reintroduce;
  end;

  TfpgMimeDataItemList = specialize TFPGObjectList<TfpgMimeDataItem>;


  TfpgMimeDataBase = class(TObject)
  private
    { TODO: This is wrong, we must have one Data Storage object }
    FDataList: TObjectList;
    FUrlList: TList;
    function    GetItem(AIndex: Integer): TfpgMimeDataItem;
    function    GetObject(AMimeType: String): TObject;
    function    Geturls: TList;
    procedure   SetObject(AMimeType: String; AValue: TObject);
    procedure   Seturls(const AValue: TList);
    function    GetText: TfpgString;
    procedure   SetText(const AValue: TfpgString);
    function    GetHTML: TfpgString;
    procedure   SetHTML(const AValue: TfpgString);
    function    GetCount: integer;
  public
    constructor Create;
    destructor  Destroy; override;
    procedure   Clear;
    function    HasFormat(const AMimeType: TfpgString): boolean;
    function    Formats: TStrings;
    function    GetData(const AMimeType: TfpgString): Variant;
    procedure   SetData(const AMimeType: TfpgString; const AData: Variant);
    property    Items[AIndex: Integer]: TfpgMimeDataItem read GetItem; default;
    property    urls: TList read Geturls write Seturls;
    property    Text: TfpgString read GetText write SetText;
    property    HTML: TfpgString read GetHTML write SetHTML;
    property    Obj[AMimeType: String]: TObject read GetObject write SetObject; // defaults to MIME_OBJECT if blank
    property    Count: integer read GetCount;
  end;


  TfpgDragBase = class(TObject)
  protected
    FSource: TfpgWidgetBase;
    FDragging: Boolean;
    FMimeData: TfpgMimeDataBase;
  protected
    function	GetSource: TfpgWidgetBase; virtual;
  public
    constructor Create(ASource: TfpgWidgetBase);
    destructor  Destroy; override;
    function    Execute(const ADropActions: TfpgDropActions; const ADefaultAction: TfpgDropAction = daCopy): TfpgDropAction; virtual; abstract;
  end;


  TfpgDropBase = class(TObject)
  protected
    type
        TDropStatus = (dsUnassigned, dsAccepted, dsRejected, dsDropped);
  private
    FCanDrop: Boolean;
    FMimeChoice: TfpgString;
    FMimetypes: TfpgMimeDataItemList;
    //FTargetWin: TfpgWindowBase;
    FTargetWidget: TfpgWidgetBase;
    FTargetWindow: TfpgWindowBase;
    procedure   SetTargetWidget(AValue: TfpgWidgetBase);
    procedure   SetTargetWindow(AValue: TfpgWindowBase);
  protected
    FDropStatus: TDropStatus;
    FMousePos: TfpgPoint;
    FWinMousePos: TfpgPoint;
    FSourceWidget: TfpgWidgetBase;
    FDropData: Variant;
    procedure   Leave;
    procedure   Enter;
    // core calls these methods
    procedure   SetPosition(AX, AY: Integer);
    procedure   DataDropComplete; virtual;
    procedure   SetDropData(AData: Variant);
    // core implements these methods
    function    GetDropAction: TfpgDropAction; virtual; abstract;
    procedure   SetDropAction(AValue: TfpgDropAction); virtual; abstract;
    function    GetWindowForDrop: TfpgWindowBase; virtual; abstract;
    //
    procedure   AcceptDrop; virtual;
    procedure   RejectDrop; virtual;
    property    DropStatus: TDropStatus read FDropStatus;
    property    TargetWidget: TfpgWidgetBase read FTargetWidget write SetTargetWidget;
    property    TargetWindow: TfpgWindowBase read FTargetWindow write SetTargetWindow;
  public
    constructor Create; virtual;
    destructor  Destroy; override;
    property    Mimetypes: TfpgMimeDataItemList read FMimetypes;
    property    MimeChoice: TfpgString read FMimeChoice write FMimeChoice;
    property    DropAction: TfpgDropAction read GetDropAction write SetDropAction;
    property    SourceWidget: TfpgWidgetBase read FSourceWidget;
    property    Widget: TfpgWidgetBase read FTargetWidget;
    property    MousePos: TfpgPoint read FMousePos;
    property    CanDrop: Boolean read FCanDrop write FCanDrop;
  end;


  TfpgBaseTimer = class(TObject)
  private
    FNextAlarm: QWord;      { monotonic timestamp in milliseconds (via GetTickCount64) }
    FInterval: integer;
    FOnTimer: TNotifyEvent;
    procedure   SetInterval(const AValue: integer);
  protected
    FEnabled: boolean;
    procedure   SetEnabled(const AValue: boolean); virtual;
  public
    constructor Create(AInterval: integer); virtual;
    destructor  Destroy; override;
    procedure   CheckAlarm(ACurrentTime: QWord);
    procedure   Reset;
    procedure   Pause(ASeconds: integer);
    property    Enabled: boolean read FEnabled write SetEnabled;
    property    NextAlarm: QWord read FNextAlarm;
    { Interval is in milliseconds. }
    property    Interval: integer read FInterval write SetInterval;
    property    OnTimer: TNotifyEvent read FOnTimer write FOnTimer;
  end;


  TfpgSystemTrayHandlerBase = class(TfpgComponent)
  public
    procedure   Show; virtual; abstract;
    procedure   Hide; virtual; abstract;
    function    IsSystemTrayAvailable: boolean; virtual; abstract;
    function    SupportsMessages: boolean; virtual; abstract;
  end;


operator = (const r1,r2 : TfpgRect) b : boolean;
operator = (const A, B: TfpgPoint): Boolean;
operator := (const A: TfpgPoint): TPoint;
operator := (const A: TPoint): TfpgPoint;
operator in (const A: TfpgString; const B: array of TfpgString): Boolean;


{ ********  Helper functions  ******** }
{ Keyboard }
function  KeycodeToText(AKey: Word; AShiftState: TShiftState): string;
function  CheckClipboardKey(AKey: Word;  AShiftstate: TShiftState): TClipboardKeyType;

{ Color }
function  fpgColorToRGBTriple(const AColor: TfpgColor): TRGBTriple;
function  RGBTripleTofpgColor(const AColor: TRGBTriple): TfpgColor;
function  fpgGetRed(const AColor: TfpgColor): byte;
function  fpgGetGreen(const AColor: TfpgColor): byte;
function  fpgGetBlue(const AColor: TfpgColor): byte;
function  fpgGetAlpha(const AColor: TfpgColor): byte;
function  fpgGetAvgColor(const AColor1, AColor2: TfpgColor): TfpgColor;
function  fpgColor(const ARed, AGreen, ABlue: byte): TfpgColor;
function  fpgColor(const ARed, AGreen, ABlue, AAlpha: byte): TfpgColor;
function  fpgDarker(const AColor: TfpgColor; APercent: Byte = 50): TfpgColor;
function  fpgLighter(const AColor: TfpgColor; APercent: Byte = 50): TfpgColor;


{ Points }
procedure SortRect(var ARect: TRect);
procedure SortRect(var ARect: TfpgRect);
procedure SortRect(var left, top, right, bottom: integer);



implementation

uses
  fpg_main,  // needed for fpgApplication & fpgNamedColor
  fpg_utils, // needed for fpgFileList
  fpg_constants,
  fpg_window,// needed for SetParameters
  fpg_form,  // needed for fpgApplication.CreateForms()
  fpg_widget,// needed for ActiveWidget
  typinfo,
  dateutils,
  math,
  regexpr;


const
  NoDefault = $80000000;
  tkPropsWithDefault = [tkInteger, tkChar, tkSet, tkEnumeration];

operator:=(const A: TfpgPoint): TPoint;
begin
  Result.X:=A.X;
  Result.Y:=A.Y;
end;

operator:=(const A: TPoint): TfpgPoint;
begin
  Result.X:=A.X;
  Result.Y:=A.Y;
end;

operator in(const A: TfpgString; const B: array of TfpgString): Boolean;
var
  i: Integer;
begin
  Result := False;
  for i := Low(B) to High(B) do
    if B[i] = A then
      Exit(True);
end;

operator=(const A, B: TfpgPoint): Boolean;
begin
  Result := (A.X = B.X) and (A.Y = B.Y);
end;

operator=(const r1, r2: TfpgRect)b: boolean;
begin
  Result := CompareMem(@r1, @r2, SizeOf(TfpgRect));
end;

type
  TWidgetHack = class(TfpgWidget);
  TDropHandlerAccess = class(TfpgDropHandler);

function KeycodeToText(AKey: Word; AShiftState: TShiftState): string;

  function GetASCIIText: String;
  var
    c: Char;
  begin
    result := '';
    c := Chr(AKey and $ff);
    case c of
      #13:  Result := Result + rsKeyEnter;
      #127: Result := Result + rsKeyDel;
      else
        Result := Result + c;
    end;
  end;

var
  s: String;
begin
  SetLength(Result, 0);

  { The order of these three are imprortant - don't change them }
  if ssCtrl in AShiftState then
    Result := Result + rsKeyCtrl;
  if ssAlt in AShiftState then
    Result := Result + rsKeyAlt;
  if ssShift in AShiftState then
    Result := Result + rsKeyShift;
  if ssMeta in AShiftState then
    Result := Result + rskeyMeta;

  if (AKey > Ord(' ')) and (AKey < 255) then
  begin
    Result := Result + GetASCIIText;
    Exit; //==>
  end;

  case AKey of
    keyNul:           s := 'Null';
    keyBackSpace:     s := rsKeyBksp;
    keyTab:           s := rsKeyTab;
    keyLinefeed:      s := 'Linefeed';
    keyReturn:        s := rsKeyEnter;
    keyEscape:        s := rsKeyEsc;
    Ord(' '):         s := rsKeySpace;
    keyDelete:        s := rsKeyDel;
    keyVoid:          s := 'Void';
    keyBreak:         s := 'Break';
    keyScrollForw:    s := 'ScrollForw';
    keyScrollBack:    s := 'ScrollBack';
    keyBoot:          s := 'Boot';
    keyCompose:       s := 'Compose';
    keySAK:           s := 'SAK';
    keyUndo:          s := 'Undo';
    keyRedo:          s := 'Redo';
    keyMenu:          s := 'Menu';
    keyCancel:        s := 'Cancel';
    keyPrintScreen:   s := 'PrtScr';
    keyExecute:       s := 'Exec';
    keyFind:          s := 'Find';
    keyBegin:         s := 'Begin';
    keyClear:         s := 'Clear';
    keyInsert:        s := rsKeyIns;
    keySelect:        s := 'Select';
    keyMacro:         s := 'Macro';
    keyHelp:          s := 'Help';
    keyDo:            s := 'Do';
    keyPause:         s := 'Pause';
    keySysRq:         s := 'SysRq';
    keyModeSwitch:    s := 'ModeSw';
    keyUp:            s := rsKeyUp;
    keyDown:          s := rsKeyDown;
    keyLeft:          s := rsKeyLeft;
    keyRight:         s := rsKeyRight;
    keyPrior:         s := rsKeyPgUp;
    keyNext:          s := rsKeyPgDn;
    keyHome:          s := rsKeyHome;
    keyEnd:           s := rsKeyEnd;
    keyF0..keyF64:    s := 'F' + IntToStr(AKey - keyF0);
    keyP0..keyP9:     s := 'KP' + Chr(AKey - keyP0 + Ord('0'));
    keyPA..keyPF:     s := 'KP' + Chr(AKey - keyPA + Ord('A'));
    keyPPlus, keyPMinus, keyPSlash, keyPStar, keyPEqual, keyPSeparator,
      keyPDecimal, keyPParenLeft, keyPParenRight, keyPSpace, keyPEnter,
      keyPTab:        s := 'KP' + GetASCIIText;
    keyPPlusMinus:    s := 'KPPlusMinus';
    keyPBegin:        s := 'KPBegin';
    keyPF1..keyPF9:   s := 'KPF' + IntToStr(AKey - keyPF1);
    keyShiftL:        s := 'ShiftL';
    keyShiftR:        s := 'ShiftR';
    keyCtrlL:         s := 'CtrlL';
    keyCtrlR:         s := 'CtrlR';
    keyAltL:          s := 'AltL';
    keyAltR:          s := 'AltR';
    keyMetaL:         s := 'MetaL';
    keyMetaR:         s := 'MetaR';
    keySuperL:        s := 'SuperL';
    keySuperR:        s := 'SuperR';
    keyHyperL:        s := 'HyperL';
    keyHyperR:        s := 'HyperR';
    keyAltGr:         s := 'AltGr';
    keyCaps:          s := 'Caps';
    keyNum:           s := 'Num';
    keyScroll:        s := 'Scroll';
    keyShiftLock:     s := 'ShiftLock';
    keyCtrlLock:      s := 'CtrlLock';
    keyAltLock:       s := 'AltLock';
    keyMetaLock:      s := 'MetaLock';
    keySuperLock:     s := 'SuperLock';
    keyHyperLock:     s := 'HyperLock';
    keyAltGrLock:     s := 'AltGrLock';
    keyCapsLock:      s := 'CapsLock';
    keyNumLock:       s := 'NumLock';
    keyScrollLock:    s := 'ScrollLock';
    keyDeadRing:      s := 'DeadRing';
    keyDeadCaron:     s := 'DeadCaron';
    keyDeadOgonek:    s := 'DeadOgonek';
    keyDeadIota:      s := 'DeadIota';
    keyDeadDoubleAcute:     s := 'DeadDoubleAcute';
    keyDeadBreve:           s := 'DeadBreve';
    keyDeadAboveDot:        s := 'DeadAboveDot';
    keyDeadBelowDot:        s := 'DeadBelowDot';
    keyDeadVoicedSound:     s := 'DeadVoicedSound';
    keyDeadSemiVoicedSound: s := 'DeadSemiVoicedSound';
    keyDeadAcute:           s := 'DeadAcute';
    keyDeadCedilla:         s := 'DeadCedilla';
    keyDeadCircumflex:      s := 'DeadCircumflex';
    keyDeadDiaeresis:       s := 'DeadDiaeresis';
    keyDeadGrave:           s := 'DeadGrave';
    keyDeadTilde:           s := 'DeadTilde';
    keyDeadMacron:          s := 'DeadMacron';

    keyEcuSign:       s := 'Ecu';
    keyColonSign:     s := 'Colon';
    keyCruzeiroSign:  s := 'Cruzeiro';
    keyFFrancSign:    s := 'FFranc';
    keyLiraSign:      s := 'Lira';
    keyMillSign:      s := 'Mill';
    keyNairaSign:     s := 'Naira';
    keyPesetaSign:    s := 'Peseta';
    keyRupeeSign:     s := 'Rupee';
    keyWonSign:       s := 'Won';
    keyNewSheqelSign: s := 'NewShequel';
    keyDongSign:      s := 'Dong';
    keyEuroSign:      s := 'Euro';
  else
    s := '#' + IntToHex(AKey, 4);
  end;
  Result := Result + s;
end;

function CheckClipboardKey(AKey: Word; AShiftstate: TShiftState): TClipboardKeyType;
var
  c: string;
  ModKey: TShiftState;
begin
  Result := ckNone;

  // On macOS, Command key is used for shortcuts (mapped to ssMeta)
  // On other platforms, Ctrl key is used
  {$IFDEF DARWIN}
  ModKey := [ssMeta];
  {$ELSE}
  ModKey := [ssCtrl];
  {$ENDIF}

  if AKey = keyInsert then
  begin
    if (AShiftstate = [ssCtrl]) then
      Result := ckCopy
    else if (AShiftstate = [ssShift]) then
      Result := ckPaste;
  end
  else if (AKey = keyDelete) and (AShiftstate = [ssShift]) then
    Result := ckCut
  else if (AShiftstate = ModKey) then
  begin
    c := UpCase(KeycodeToText(AKey, []));   // case is not important, so uppercase it
    if c = 'C' then
      Result := ckCopy
    else if c = 'V' then
      Result := ckPaste
    else if c = 'X' then
      Result := ckCut;
  end  { if/else }
end;

function fpgColorToRGBTriple(const AColor: TfpgColor): TRGBTriple;
begin
  with Result do
  begin
    Red   := fpgGetRed(AColor);
    Green := fpgGetGreen(AColor);
    Blue  := fpgGetBlue(AColor);
    Alpha := fpgGetAlpha(AColor);
  end
end;

function RGBTripleTofpgColor(const AColor: TRGBTriple): TfpgColor;
begin
  Result := AColor.Blue or (AColor.Green shl 8) or (AColor.Red shl 16) or (AColor.Alpha shl 24);
end;

function fpgGetRed(const AColor: TfpgColor): byte;
var
  c: TfpgColor;
begin
  c := fpgColorToRGB(AColor);
  // AARRGGBB format
  Result := (c shr 16) and $FF;
end;

function fpgGetGreen(const AColor: TfpgColor): byte;
var
  c: TfpgColor;
begin
  c := fpgColorToRGB(AColor);
  // AARRGGBB format
  Result := (c shr 8) and $FF;
end;

function fpgGetBlue(const AColor: TfpgColor): byte;
var
  c: TfpgColor;
begin
  c := fpgColorToRGB(AColor);
  // AARRGGBB format
  Result := c and $FF;
end;

function fpgGetAlpha(const AColor: TfpgColor): byte;
var
  c: TfpgColor;
begin
  c := fpgColorToRGB(AColor);
  // AARRGGBB format
  Result := (c shr 24) and $FF;
end;

function fpgGetAvgColor(const AColor1, AColor2: TfpgColor): TfpgColor;
var
  c1, c2: TRGBTriple;
  avg: TRGBTriple;
begin
  c1 := fpgColorToRGBTriple(AColor1);
  c2 := fpgColorToRGBTriple(AColor2);
  avg.Red   := c1.Red + (c2.Red - c1.Red) div 2;
  avg.Green := c1.Green + (c2.Green - c1.Green) div 2;
  avg.Blue  := c1.Blue + (c2.Blue - c1.Blue) div 2;
  avg.Alpha := c1.Alpha + (c2.Alpha - c1.Alpha) div 2;
  Result := RGBTripleTofpgColor(avg);
end;

function fpgColor(const ARed, AGreen, ABlue: byte): TfpgColor;
begin
  { color is always fully opaque }
  Result := ABlue or (AGreen shl 8) or (ARed shl 16) or ($FF shl 24);
end;

function fpgColor(const ARed, AGreen, ABlue, AAlpha: byte): TfpgColor;
begin
  Result := ABlue or (AGreen shl 8) or (ARed shl 16) or (AAlpha shl 24);
end;

function fpgDarker(const AColor: TfpgColor; APercent: Byte): TfpgColor;
var
  lColor: TRGBTriple;
begin
  lColor.Red := fpgGetRed(AColor);
  lColor.Green := fpgGetGreen(AColor);
  lColor.Blue := fpgGetBlue(AColor);
  lColor.Red := Round(lColor.Red*APercent/100);
  lColor.Green := Round(lColor.Green*APercent/100);
  lColor.Blue := Round(lColor.Blue*APercent/100);
  Result := RGBTripleTofpgColor(lColor);
end;

function fpgLighter(const AColor: TfpgColor; APercent: Byte): TfpgColor;
var
  lColor: TRGBTriple;
begin
  lColor.Red := fpgGetRed(AColor);
  lColor.Green := fpgGetGreen(AColor);
  lColor.Blue := fpgGetBlue(AColor);
  lColor.Red := Round((lColor.Red*APercent/100) + (255 - APercent/100*255));
  lColor.Green := Round((lColor.Green*APercent/100) + (255 - APercent/100*255));
  lColor.Blue := Round((lColor.Blue*APercent/100) + (255 - APercent/100*255));
  Result := RGBTripleTofpgColor(lColor);
end;

procedure SortRect(var ARect: TRect);
begin
  with ARect do
    SortRect(left, top, right, bottom);
end;

procedure SortRect(var ARect: TfpgRect);
var
  r: TfpgCoord;
  b: TfpgCoord;
begin
  r := ARect.Right;
  b := ARect.Bottom;
  SortRect(ARect.Left, ARect.Top, r, b);
  ARect.SetRight(r);
  ARect.SetBottom(b);
end;

procedure SortRect(var left, top, right, bottom: integer);
var
  r: integer;
begin
  if left > right then
  begin
    r       := left;
    left    := right;
    right   := r;
  end;
  if top > bottom then
  begin
    r       := top;
    top     := bottom;
    bottom  := r;
  end;
end;

// This function uses RTTI to automatically set the default values of properties.
// That means we don't have to do it in the constructor anymore! :-)
procedure SetDefaults(Obj: TObject);
var
  PropInfos: PPropList;
  Count, Loop: Integer;
begin
  PropInfos := nil;
  { Find out how many properties we'll be considering }
  Count := GetPropList(Obj.ClassInfo, tkPropsWithDefault, nil);
  { Allocate memory to hold their RTTI data }
  GetMem(PropInfos, Count * SizeOf(PPropInfo));
  try
    { Get hold of the property list in our new buffer }
    GetPropList(Obj.ClassInfo, tkPropsWithDefault, PropInfos);
    { Loop through all the selected properties }
    for Loop := 0 to Count - 1 do
    begin
      with PropInfos^[Loop]^ do
      begin
        { If there is supposed to be a default value... }
        if Default <> NoDefault then
          { ...then jolly well set it }
          SetOrdProp(Obj, PropInfos^[Loop], Default)
      end;
    end;
  finally
    FreeMem(PropInfos, Count * SizeOf(PPropInfo));
  end;
end;

{ TfpgDropBase }

procedure TfpgDropBase.SetTargetWidget(AValue: TfpgWidgetBase);
begin
  if FTargetWidget=AValue then Exit;

  // check if we need to notify an old widget if we
  if Assigned(FTargetWidget) and (AValue <> FTargetWidget) then
    Leave;

  FTargetWidget:=AValue;

  if Assigned(FTargetWidget) then
    Enter;
end;

procedure TfpgDropBase.SetTargetWindow(AValue: TfpgWindowBase);
begin
  if FTargetWindow=AValue then Exit;

  if Assigned(FTargetWindow) then
    Leave;

  FTargetWindow:=AValue;
end;

procedure TfpgDropBase.Leave;
var
  w: TWidgetHack;
  msgp: TfpgMessageParams;
begin
  if (FTargetWidget <> nil) and (DropStatus <> dsDropped) then { nil would be first time in, so there is no last window }
  begin
    msgp.drop.Drop := Self;
    fpgSendMessage(nil, TargetWidget, FPGM_DROPEXIT, msgp);

    w := TWidgetHack(FTargetWidget as TfpgWidget);

    if Assigned(w.DropHandler) then
      TDropHandlerAccess(w.DropHandler).Leave(TfpgDrop(Self));

    FTargetWidget := nil;
  end;
end;

procedure TfpgDropBase.Enter;
var
  w: TWidgetHack = nil;
  msgp: TfpgMessageParams;
begin
  if FTargetWidget <> nil then
  begin
    msgp.drop.Drop := Self;
    fpgSendMessage(nil, FTargetWidget, FPGM_DROPENTER, msgp);

    w := TWidgetHack(FTargetWidget as TfpgWidget);

    if Assigned(w.DropHandler) then
      TDropHandlerAccess(w.DropHandler).Enter(TfpgDrop(Self));
  end;
end;

procedure TfpgDropBase.SetPosition(AX, AY: Integer);
var
  win: TfpgWindowBase;
  w: TWidgetHack;
  msgp: TfpgMessageParams;
begin
  // See if the position has changed
  if (FWinMousePos.X = AX) and (FWinMousePos.Y = AY) then
    Exit;// =>

  FDropStatus:=dsUnassigned;

  FWinMousePos := fpgPoint(AX, AY);

  win := GetWindowForDrop;

  // Setting TargetWidget will trigger drag enter and leave events if needed.
  // In OnEnter the widget will check the mimetypes for an acceptable type and reject or accept from that.
  TargetWidget := TfpgWidget(win.FindWidgetFromWindowPoint(AX,AY));

  w := TWidgetHack(TargetWidget);
  // convert window cordinates to widget coordinates
  w.WindowToWidget(AX, AY);

  msgp.drop.Drop := Self;
  msgp.drop.x:=AX;
  msgp.drop.y:=AY;
  fpgSendMessage(nil, TargetWidget, FPGM_DROPMOVE, msgp);
  if Assigned(w.DropHandler) then
  begin
    FMousePos := fpgPoint(AX, AY);

    TDropHandlerAccess(w.DropHandler).Move(TfpgDrop(Self), AX, AY);
    // the Move handler should set CanDrop
    if CanDrop then
      AcceptDrop;
  end;

    // if it hasn't chosen or there's no handler then default to reject.
  if DropStatus = dsUnassigned then
      RejectDrop;
end;

procedure TfpgDropBase.DataDropComplete;
var
  w: TWidgetHack;
  msgp: TfpgMessageParams;
begin
  if Assigned(TargetWidget) then
  begin
    w := TWidgetHack(TargetWidget);
    if Assigned(w.DropHandler) and (DropStatus = dsAccepted) then
    begin
      msgp.drop.Drop := Self;
      fpgSendMessage(nil, TargetWidget, FPGM_DROPDROP, msgp);
      TDropHandlerAccess(w.DropHandler).Drop(TfpgDrop(Self), FDropData);
      FDropStatus := dsDropped;
    end;
  end;
end;

procedure TfpgDropBase.SetDropData(AData: Variant);
begin
  FDropData := AData;
end;

constructor TfpgDropBase.Create;
begin
  FWinMousePos := fpgPoint(-1,-1);
  FMimetypes:=TfpgMimeDataItemList.Create(True);
end;

destructor TfpgDropBase.Destroy;
begin
  FDropData:=nil;
  TargetWidget := nil; // sends leave event if needed
  FreeAndNil(FMimetypes);
  inherited Destroy;
end;

procedure TfpgDropBase.AcceptDrop;
begin
  FDropStatus:=dsAccepted;
end;

procedure TfpgDropBase.RejectDrop;
begin
  FDropStatus:=dsRejected;
end;

{ TfpgWidgetBase }

function TfpgWidgetBase.GetWindow: TfpgWindowBase;
begin
  Result := nil;
  if HasOwnWindow then
    Result := FWindow
  else if Assigned(FParent) then
    Result := FParent.Window;
end;

function TfpgWidgetBase.GetWindowAllocated: Boolean;
begin
  Result := Window <> nil;
end;

procedure TfpgWidgetBase.SetMinHeight(AValue: TfpgCoord);
begin
  if FMinHeight=AValue then Exit;
  FMinHeight:=AValue;
  Include(FDirtyFlags, wdfConstraints);
end;

procedure TfpgWidgetBase.SetMinWidth(AValue: TfpgCoord);
begin
  if FMinWidth=AValue then Exit;
  FMinWidth:=AValue;
  Include(FDirtyFlags, wdfConstraints);
end;

procedure TfpgWidgetBase.SetHasOwnWindow(AValue: Boolean);
begin
  if FHasOwnWindow=AValue then Exit;
  if WindowAllocated then
  begin
    if FHasOwnWindow then
      Window.Free;
    FHasOwnWindow:=AValue;
    DoAllocateWindowHandle;
    Window.AllocateWindowHandle;
    Window.SetWindowVisible(TfpgWidget(Self).Visible);
    UpdatePosition;
  end
  else
    FHasOwnWindow:=AValue;
end;

procedure TfpgWidgetBase.SetMouseCursor(const AValue: TMouseCursor);
begin
  FMouseCursor:=AValue;
  if WindowAllocated and (Window.CurrentWidget = Self) then
    Window.MouseCursor:=FMouseCursor;
end;

function TfpgWidgetBase.ConstraintWidth(NewWidth: TfpgCoord): TfpgCoord;
begin
  Result := NewWidth;
  if (MaxWidth >= MinWidth) and (Result > MaxWidth) and (MaxWidth > 0) then
    Result := MaxWidth;
  if Result < MinWidth then
    Result := MinWidth;
end;

function TfpgWidgetBase.ConstraintHeight(NewHeight: TfpgCoord): TfpgCoord;
begin
  Result := NewHeight;
  if (MaxHeight >= MinHeight) and (Result > MaxHeight) and (MaxHeight > 0) then
    Result := MaxHeight;
  if Result < MinHeight then
    Result := MinHeight;
end;

procedure TfpgWidgetBase.DoDragStartDetected;
begin
  if Assigned(FOnDragStartDetected) then
    FOnDragStartDetected(self);
end;

function TfpgWidgetBase.WidgetBoundsInWindow: TfpgRect;
var
  l,t: TfpgCoord;
begin
  l := 0;
  t := 0;
  WidgetToWindow(l,t);
  Result.SetRect(l,t,ActualWidth,ActualHeight);
end;

procedure TfpgWidgetBase.AddChild(AChild: TfpgWidgetBase);
begin
  if AChild.Owner <> self then
    InsertComponent(AChild);
  AChild.FParent := Self;
end;

procedure TfpgWidgetBase.RemoveChild(AChild: TfpgWidgetBase);
begin
  RemoveComponent(AChild);
  AChild.FParent := nil;
end;

procedure TfpgWidgetBase.SetParent(const AValue: TfpgWidgetBase);
begin
  if FParent <> nil then
    FParent.RemoveChild(Self);
  if AValue <> nil then
    AValue.AddChild(Self);
end;

function TfpgWidgetBase.GetParent: TfpgWidgetBase;
begin
  Result := FParent;
end;

function TfpgWidgetBase.GetCanvas: TfpgCanvasBase;
begin
  Result := FCanvas;
end;

procedure TfpgWidgetBase.SetTop(const AValue: TfpgCoord);
begin
  HandleMove(FLeft, AValue);
end;

procedure TfpgWidgetBase.SetLeft(const AValue: TfpgCoord);
begin
  HandleMove(AValue, FTop);
end;

procedure TfpgWidgetBase.SetHeight(const AValue: TfpgCoord);
var
  NeedsResize: Boolean;
begin
  // Width/Height properties express developer's intent for preferred size
  NeedsResize := FPreferredSize.H <> AValue;

  if NeedsResize then
  begin
    FPreferredSize.H := AValue;

    // Without layout manager: also apply actual size immediately (backward compatibility)
    // With layout manager: layout manager will call HandleResize with constrained size
    if not Assigned(Parent) or not (Parent is TfpgWidget) or
       not Assigned(TfpgWidget(Parent).LayoutManager) then
    begin
      HandleResize(FWidth, AValue);
    end;

    DoPreferredSizeChanged;
  end;
end;

procedure TfpgWidgetBase.SetWidth(const AValue: TfpgCoord);
var
  NeedsResize: Boolean;
begin
  // Width/Height properties express developer's intent for preferred size
  NeedsResize := FPreferredSize.W <> AValue;

  if NeedsResize then
  begin
    FPreferredSize.W := AValue;

    // Without layout manager: also apply actual size immediately (backward compatibility)
    // With layout manager: layout manager will call HandleResize with constrained size
    if not Assigned(Parent) or not (Parent is TfpgWidget) or
       not Assigned(TfpgWidget(Parent).LayoutManager) then
    begin
      HandleResize(AValue, FHeight);
    end;

    DoPreferredSizeChanged;
  end;
end;

procedure TfpgWidgetBase.HandleMove(x, y: TfpgCoord);
begin
  if (FLeft <> x) or (FTop <> y) then
  begin
    if not (csLoading in ComponentState) then
    begin
      FPrevLeft := FLeft;
      FPrevTop := FTop;
    end
    else
    begin
      FPrevLeft := x;
      FPrevTop := y;
    end;
    FLeft := x;
    FTop := y;
    if (FLeft <> FPrevLeft) or (FTop <> FPrevTop) then
      Include(FDirtyFlags, wdfPosition);
  end;
end;

procedure TfpgWidgetBase.HandleResize(AWidth, AHeight: TfpgCoord);
var
  ConstrainedWidth, ConstrainedHeight: TfpgCoord;
begin
  ConstrainedWidth := ConstraintWidth(AWidth);
  ConstrainedHeight := ConstraintHeight(AHeight);

  if (FWidth <> ConstrainedWidth) or (FHeight <> ConstrainedHeight) then
  begin
    if not (csLoading in ComponentState) then
    begin
      FPrevWidth := FWidth;
      FPrevHeight := FHeight;
    end
    else
    begin
      FPrevWidth := ConstrainedWidth;
      FPrevHeight := ConstrainedHeight;
    end;
    FWidth := ConstrainedWidth;
    FHeight := ConstrainedHeight;

    if (FWidth <> FPrevWidth) or (FHeight <> FPrevHeight) then
      Include(FDirtyFlags, wdfSize);
  end;
end;

constructor TfpgWidgetBase.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FWidth := 10;
  FHeight := 10;
  FMinWidth := 2;   // Prevent widgets from becoming invisible
  FMinHeight := 2;
  FPreferredSize.SetSize(0, 0);  // 0 = not explicitly set, calculate from content
  FFont := fpgApplication.FontManager.GetFont(FPG_DEFAULT_FONT_DESC);  // Default font for all widgets
end;

destructor TfpgWidgetBase.Destroy;
begin
  FFont := nil;
  inherited Destroy;
end;

procedure TfpgWidgetBase.AfterConstruction;
begin
  inherited AfterConstruction;
end;

function TfpgWidgetBase.Right: TfpgCoord;
begin
  Result := Left+ActualWidth-1;
end;

function TfpgWidgetBase.Bottom: TfpgCoord;
begin
  Result := Top+ActualHeight-1;
end;

procedure TfpgWidgetBase.UpdatePosition;
begin
  DoUpdatePosition;
end;

procedure TfpgWidgetBase.DoCalculatePreferredSize(var ASize: TfpgSize);
begin
  // Base class default: return a sensible default size when not explicitly set
  // Subclasses (like TfpgLabel) override this to calculate from content
  ASize.SetSize(10, 10);
end;

function TfpgWidgetBase.GetPreferredSize: TfpgSize;
begin
  // If explicitly set by developer, return that (allows clipping content)
  // Otherwise, call virtual method to calculate from content
  if (FPreferredSize.W = 0) and (FPreferredSize.H = 0) then
    DoCalculatePreferredSize(Result)  // Virtual - widgets can override
  else
    Result := FPreferredSize;   // Explicit value overrides calculation
end;

procedure TfpgWidgetBase.SetPreferredSize(const AValue: TfpgSize);
begin
  if (FPreferredSize.W <> AValue.W) or (FPreferredSize.H <> AValue.H) then
  begin
    FPreferredSize := AValue;

    // During construction, also initialize actual size
    // After construction, layout managers will handle actual size
    if (csLoading in ComponentState) then
    begin
      FWidth := AValue.W;
      FHeight := AValue.H;
    end;

    DoPreferredSizeChanged;
  end;
end;

function TfpgWidgetBase.GetFontDesc: string;
begin
  if FFont <> nil then
    Result := FFont.FontDesc
  else
    Result := FPG_DEFAULT_FONT_DESC;
end;

procedure TfpgWidgetBase.SetFontDesc(const AValue: string);
begin
  FFont := nil;  // Release old font reference (font manager owns fonts)
  FFont := fpgApplication.FontManager.GetFont(AValue);
end;

procedure TfpgWidgetBase.SetVisible(const AValue: boolean);
begin
  if FVisible = AValue then
    Exit;
  FVisible := AValue;
end;

function TfpgWidgetBase.GetWidth: TfpgCoord;
begin
  Result := GetPreferredSize.W;
end;

function TfpgWidgetBase.GetHeight: TfpgCoord;
begin
  Result := GetPreferredSize.H;
end;

function TfpgWidgetBase.GetActualSize: TfpgSize;
begin
  Result.W := FWidth;
  Result.H := FHeight;
end;

procedure TfpgWidgetBase.DoPreferredSizeChanged;
begin
  // Base class does nothing - subclasses can override
end;

procedure TfpgWidgetBase.UpdateWindowPosition;
begin
  UpdatePosition;
end;

procedure TfpgWidgetBase.MoveWidget(const x: TfpgCoord; const y: TfpgCoord);
begin
  Left := x;
  Top := y;
  UpdatePosition;
end;

procedure TfpgWidgetBase.MoveAndResize(ALeft, ATop, AWidth, AHeight: TfpgCoord);
var
  HasLayoutManager: Boolean;
begin
  // Check if this widget has a layout manager managing it
  HasLayoutManager := Assigned(Parent) and (Parent is TfpgWidget) and
                     Assigned(TfpgWidget(Parent).LayoutManager);

  if HasLayoutManager or not (csLoading in ComponentState) then
  begin
    // Runtime OR managed by layout: Apply actual position and size via Handle* methods
    // Layout managers should always use this path, even during construction
    if (ALeft <> FLeft) or (ATop <> FTop) then
      HandleMove(ALeft, ATop);
    if (AWidth <> FWidth) or (AHeight <> FHeight) then
      HandleResize(AWidth, AHeight);
  end
  else
  begin
    // During construction WITHOUT layout manager: Set preferred size via properties, then set actual position/size
    Left   := ALeft;    // Sets FLeft via SetLeft
    Top    := ATop;     // Sets FTop via SetTop
    Width  := AWidth;   // Sets FPreferredSize.W via SetWidth
    Height := AHeight;  // Sets FPreferredSize.H via SetHeight
    // Also set actual size during construction (position already set by Left/Top properties)
    HandleResize(AWidth, AHeight);  // Sets FWidth, FHeight
  end;
  UpdatePosition;
end;

procedure TfpgWidgetBase.SetPosition(ALeft, ATop, AWidth, AHeight: TfpgCoord);
begin
  // Deprecated convenience wrapper - use properties directly
  Left   := ALeft;
  Top    := ATop;
  Width  := AWidth;
  Height := AHeight;
end;

function TfpgWidgetBase.ScreenToWidget(const AScreenPos: TPoint): TPoint;
var
  widgetpos: TPoint;
  windowpos: TPoint;
begin
  if not WindowAllocated then
    Exit(AScreenPos); // ==>

  windowpos := Point(0,0);
  widgetpos := Point(0,0);

  WidgetToWindow(widgetpos.X, widgetpos.Y);
  windowpos := Window.WindowToScreen(Window, windowpos);

  Result.X:= AScreenPos.x - (windowpos.X + widgetpos.X);
  Result.Y:= AScreenPos.y - (windowpos.Y + widgetpos.Y);
end;

function TfpgWidgetBase.WidgetToScreen(ASource: TfpgWidgetBase;
  const AScreenPos: TPoint): TPoint;
begin
  Result := AScreenPos;
  if not ASource.WindowAllocated then
    Exit; // ==>

  ASource.WidgetToWindow(Result.X, Result.Y);
  Result := ASource.Window.WindowToScreen(ASource.Window, Result);
end;

procedure TfpgWidgetBase.WidgetToWindow(var AX, AY: TfpgCoord);
var
  W: TfpgWidgetBase;
begin
  W := Self;
  while Assigned(W) and W.WindowAllocated and (not W.HasOwnWindow) and W.InheritsFrom(TfpgWidget) do
  begin
    AX := AX + W.Left;
    AY := AY + W.Top;
    W := W.Parent;
  end;
end;

procedure TfpgWidgetBase.WidgetToParent(var AX, AY: TfpgCoord);
begin
  Inc(AX, FLeft);
  Inc(AY, FTop);
end;

procedure TfpgWidgetBase.ParentToWidget(var AX, AY: TfpgCoord);
begin
  Dec(AX, FLeft);
  Dec(AY, FTop);
end;

procedure TfpgWidgetBase.WindowToWidget(var AX, AY: TfpgCoord);
var
  W: TfpgWidgetBase;
begin
  W := Self;
  while Assigned(W) and W.WindowAllocated and (not W.HasOwnWindow) do
  begin
    AX := AX - W.Left;
    AY := AY - W.Top;
    W := W.Parent;
  end;
end;

function TfpgWidgetBase.HasParent: Boolean;
begin
  Result:=inherited HasParent;
end;

function TfpgWidgetBase.GetClientRect: TfpgRect;
begin
  Result.SetRect(0, 0, ActualWidth, ActualHeight);
end;

function TfpgWidgetBase.GetBoundsRect: TfpgRect;
begin
  Result.SetRect(Left, Top, ActualWidth+1, ActualHeight+1);
end;

procedure TfpgWidgetBase.CaptureMouse;
begin
  if Assigned(Window) then
    Window.CaptureMouse(Self);
end;

procedure TfpgWidgetBase.ReleaseMouse;
begin
  if Assigned(Window) then
    Window.ReleaseMouse;
end;

procedure TfpgWidgetBase.BringToFront;
begin
  if not HasOwnWindow then
  begin
    ComponentIndex:=FParent.ComponentCount-1;
  end;
end;

{ TfpgRect }

procedure TfpgRect.SetRect(const aleft, atop, awidth, aheight: TfpgCoord);
begin
  Left   := aleft;
  Top    := atop;
  Width  := awidth;
  Height := aheight;
end;

function TfpgRect.Bottom: TfpgCoord;
begin
  Result := Top + Height - 1;
end;

function TfpgRect.Right: TfpgCoord;
begin
  Result := Left + Width - 1;
end;

procedure TfpgRect.SetBottom(Value: TfpgCoord);
begin
  Height := Value - Top + 1;
end;

procedure TfpgRect.SetRight(Value: TfpgCoord);
begin
  Width := Value - Left + 1;
end;

function TfpgRect.CenterPoint: TPoint;
begin
  Result.X := (Left + Right) div 2;
  Result.Y := (Top + Bottom) div 2;
end;

function TfpgRect.CopyRect(out Dest: TfpgRect): Boolean;
begin
  Dest := Self;
  if Dest.IsRectEmpty then
  begin
    FillChar(Dest, SizeOf(Dest), 0);
    Result := False;
  end
  else
    Result := True;
end;

function TfpgRect.InflateRect(const dx: Integer; const dy: Integer): Boolean;
begin
  Result := False;
  dec(Left, dx);
  dec(Top, dy);
  inc(Width, 2*dx);
  inc(Height, 2*dy);
  Result := True;
end;

function TfpgRect.IntersectRect(out ARect: TfpgRect; const r2: TfpgRect): Boolean;
begin
  ARect := Self;
  ARect.Left := Max(Left, r2.Left);
  ARect.Top := Max(Top, r2.Top);
  ARect.SetBottom(Min(Bottom, r2.Bottom));
  ARect.SetRight(Min(Right, r2.Right));

  if ARect.IsRectEmpty then
    Result := False
  else
    Result := True;
end;

function TfpgRect.IsRectEmpty: Boolean;
begin
  Result := (Width <= 0) or (Height <= 0);
end;

function TfpgRect.IsUnassigned: Boolean;
begin
  Result := (Left or Top or Width or Height) = 0;
end;

function TfpgRect.ContainsPoint(APoint: TfpgPoint): Boolean;
begin
  Result := (APoint.X >= Left) and (APoint.X <= Right) and (APoint.Y >= Top) and (APoint.Y <= Bottom);
end;

function TfpgRect.OffsetRect(const dx: Integer; const dy: Integer): Boolean;
begin
  Result := False;
  inc(Left, dx);
  inc(Top, dy);
  Result := True;
end;

function TfpgRect.PointInRect(const APoint: TPoint): Boolean;
begin
  Result := (APoint.x >= Left) and
            (APoint.y >= Top) and
            (APoint.x <= Right) and
            (APoint.y <= Bottom);
end;

function TfpgRect.UnionRect(out ARect: TfpgRect; const r2: TfpgRect): Boolean;
begin
  ARect := Self;
  ARect.Left := Min(Left, r2.Left);
  ARect.Top := Min(Top, r2.Top);
  ARect.SetBottom(Max(Bottom, r2.Bottom));
  ARect.SetRight(Max(Right, r2.Right));

  if ARect.IsRectEmpty then
    Result := False
  else
    Result := True;
end;

procedure TfpgRect.Clear;
begin
  Top    := 0;
  Left   := 0;
  Width  := 0;
  Height := 0;
end;

function TfpgRect.ToString: TfpgString;
begin
  Result := Format('Rect left=%d top=%d right=%d bottom=%d width=%d height=%d', [Left, Top, Right, Bottom, Width, Height]);
end;


{ TfpgPoint }

procedure TfpgPoint.SetPoint(AX, AY: integer);
begin
  X := AX;
  Y := AY;
end;

function TfpgPoint.ManhattanLength: integer;
begin
  Result := Abs(X) + Abs(Y);
end;

function TfpgPoint.ManhattanLength(const PointB: TfpgPoint): integer;
begin
  Result := Abs(PointB.X-X) + Abs(PointB.Y-Y);
end;


{ TfpgSize }

procedure TfpgSize.SetSize(AWidth, AHeight: integer);
begin
  W := AWidth;
  H := AHeight;
end;


{ TfpgWindowBase }

procedure TfpgWindowBase.SetMouseCursor(const AValue: TMouseCursor);
begin
  if FMouseCursor = AValue then
    Exit; //==>
  FMouseCursor := AValue;
  DoSetMouseCursor;
end;

procedure TfpgWindowBase.NotifyWidgetsWindowAllocated;
begin
  if PrimaryWidget = nil then
    Exit; // =>

  fpgSendMessage(Self, PrimaryWidget, FPGM_WINDOW_ALLOCATED);
end;

procedure TfpgWindowBase.SetWindowOpacity(AValue: Single);
begin
  FWindowOpacity:=AValue;
end;

function TfpgWindowBase.GetPrimaryWidget: TfpgWidgetBase;
begin
  Result := TfpgWidgetBase(Owner);
end;

function TfpgWindowBase.GetHeight: TfpgCoord;
begin
  Result := FSize.H;
end;

function TfpgWindowBase.GetLeft: TfpgCoord;
begin
  Result := FPosition.X;
end;

function TfpgWindowBase.GetTop: TfpgCoord;
begin
  Result := FPosition.Y;
end;

function TfpgWindowBase.GetWidget: TfpgWidgetBase;
begin
  Result := Owner as TfpgWidgetBase;
end;

function TfpgWindowBase.GetWidth: TfpgCoord;
begin
  Result := FSize.W;
end;

function TfpgWindowBase.GetWindowState: TfpgWindowState;
begin
  Result := FWindowState;
end;

procedure TfpgWindowBase.SetWindowState(const AValue: TfpgWindowState);
begin
  // do nothing
end;

procedure TfpgWindowBase.AllocateWindowHandle;
begin
  // Prevent reallocation if window handle already exists
  if HasHandle then
    Exit; //==>

  if Assigned(Owner) then
    DoAllocateWindowHandle(TfpgWidgetBase(Owner).Parent)
  else
    DoAllocateWindowHandle(nil);
  if FMouseCursorIsDirty then
    DoSetMouseCursor;

  NotifyWidgetsWindowAllocated;
end;

procedure TfpgWindowBase.DefaultHandler(var message);
var
  msg: TfpgMessageRec absolute message;
begin
  inherited DefaultHandler(message);
  FMsg:=@msg;
  case msg.MsgCode of
    FPGM_SCROLL,
    FPGM_MOUSEDOWN,
    FPGM_MOUSEUP,
    FPGM_MOUSEMOVE,
    FPGM_DOUBLECLICK,
    FPGM_MOUSEENTER,
    FPGM_MOUSEEXIT:  DispatchMouseEvent(msg.Params.mouse.x, msg.Params.mouse.y, msg);

    FPGM_KEYCHAR,
    FPGM_KEYPRESS,
    FPGM_KEYRELEASE: DispatchKeyEvent(msg);

    //FPGM_CLOSE: Widget.Dispatch(msg);
    //FPGM_PAINT: Widget.Dispatch(msg);
    //FPGM_RESIZE: Widget.Dispatch(msg);
    //FPGM_ACTIVATE: Widget.Dispatch(msg);
    //FPGM_MOVE: Widget.Dispatch(msg);
  else
    PrimaryWidget.Dispatch(msg);
  end;
end;

function TfpgWindowBase.FindWidgetFromWindowPoint(AX, AY: TfpgCoord): TfpgWidgetBase;
begin
  Result := FindWidgetForMouseEvent(PrimaryWidget, AX, AY);
end;

procedure TfpgWindowBase.NotifyWidgetDestroying(AWidget: TfpgWidgetBase);
begin
  if TfpgWidget(AWidget).DropHandler <> nil then
    RemoveDropableWidget(AWidget);

  if FCurrentWidget = AWidget then
  begin
    FCurrentWidget := nil; // this prevents an exit message being sent to a destroyed object
    CurrentWidget := FindWidgetForMouseEvent(PrimaryWidget, LastMousePos.X, LastMousePos.Y, AWidget);
    MouseCursor:=FCurrentWidget.MouseCursor;
  end;
  if FMouseCapture = AWidget then
    ReleaseMouse;

  if FPassiveMouseCapture = AWidget then
    FPassiveMouseCapture := nil;
end;

procedure TfpgWindowBase.AddDropableWidget(AWidget: TfpgWidgetBase);
begin
  if FDropableWidgets.IndexOf(AWidget) = -1 then
    FDropableWidgets.Add(AWidget);

  DoDNDEnabled(FDropableWidgets.Count > 0);
end;

procedure TfpgWindowBase.RemoveDropableWidget(AWidget: TfpgWidgetBase);
var
  i : Integer;
begin
  i := FDropableWidgets.IndexOf(AWidget);
  if i > -1 then
    FDropableWidgets.Delete(i);

  DoDNDEnabled(FDropableWidgets.Count > 0);
end;

procedure TfpgWindowBase.ReleaseWindowHandle;
begin
  if HasHandle then
  begin
    DoReleaseWindowHandle;
  end;
  DoRemoveWindowLookup;
end;

procedure TfpgWindowBase.SetWindowTitle(const ATitle: string);
begin
  DoSetWindowTitle(ATitle);
end;

procedure  TfpgWindowBase.SetWindowAttributes(const AAttributes: TWindowAttributes);
var
  OldAttrs: TWindowAttributes;
begin
  OldAttrs:=FWindowAttributes;
  FWindowAttributes:=AAttributes;

  if not HasHandle then
    Exit; // ==>

  DoSetWindowAttributes(OldAttrs, AAttributes, False);
end;

procedure TfpgWindowBase.DispatchMouseEvent(AX, AY: TfpgCoord; var msg: TfpgMessageRec);
var
  w: TfpgWidgetBase;
begin
  LastMousePos.X:=AX;
  LastMousePos.Y:=AY;
  w := FindWidgetForMouseEvent(PrimaryWidget, AX, AY);
  CurrentWidget := w;  // setting CurrentWidget will generate the enter/leave events

  // passive captures send all messages to the widget that receives the original
  // mousedown but only while the mouse is inside the native window.
  case msg.MsgCode of
    FPGM_MOUSEUP   :
      begin
        w := FPassiveMouseCapture;
        FPassiveMouseCapture := nil;
      end;
    FPGM_MOUSEDOWN : FPassiveMouseCapture := w;
  end;

  if Assigned(FPassiveMouseCapture) then
    w := FPassiveMouseCapture;

  if Assigned(MouseCapture) then
    w := MouseCapture; // still if the mouse is captured that's where the events go

  if w = nil then
    w := PrimaryWidget;

  // Setting this to nil allows us to know if we should bother to update the cursor
  // in NotifyWidgetDestroying if the widget destroyed has the mouse focus.
  // This FPGM_MOUSEEXIT is for the native window.
  if msg.MsgCode = FPGM_MOUSEEXIT then
    FCurrentWidget := nil;

  MouseCursor:=w.MouseCursor;
  w.WindowToWidget(msg.Params.mouse.x, msg.Params.mouse.y);
  msg.Dest := w;
  w.Dispatch(msg);
end;

procedure TfpgWindowBase.DispatchKeyEvent(var msg: TfpgMessageRec);
var
  w: TfpgWidgetBase;
begin
  w := FindWidgetForKeyEvent;
  if Assigned(w) then
  begin
    msg.Dest := w;
    w.Dispatch(msg);
  end;
end;

function TfpgWindowBase.FindWidgetForMouseEvent(AWidget: TfpgWidgetBase; AX,
  AY: TfpgCoord; AInvalidWidget: TfpgWidgetBase): TfpgWidgetBase;
var
  i: Integer;
  w: TWidgetHack;
begin
  Result := AWidget;
  for i := AWidget.ComponentCount-1 downto 0 do
  begin
    w := TWidgetHack(AWidget.Components[i]);
    // we get notified a widget is destroying before it's gone from the list
    if w = AInvalidWidget then
      continue;
    if Assigned(w) and w.InheritsFrom(TfpgWidget) and not w.HasOwnWindow and w.Visible and not w.IsHidden then
    begin
      if w.WidgetBoundsInWindow.PointInRect(Point(AX, AY)) then
      begin
        Result := (FindWidgetForMouseEvent(w, AX, AY, AInvalidWidget));
        break;
      end;
    end;
  end;
end;

function TfpgWindowBase.FindWidgetForKeyEvent: TfpgWidgetBase;
var
  w: TWidgetHack;
begin
  w := TWidgetHack(PrimaryWidget);
  while Assigned(w) do
  begin
    Result := w;
    w := TWidgetHack(w.ActiveWidget);
  end;
  if Result = nil then
    Result := PrimaryWidget;
end;

procedure TfpgWindowBase.SetCurrentWidget(AValue: TfpgWidgetBase);
  procedure SendEnterExitMessage(AMessage: Integer; Target: TfpgWidgetBase);
  var
    msg: TfpgMessageRec;
  begin
    msg.Dest := Target;
    msg.MsgCode:=AMessage;
    msg.Sender := nil;
    msg.Stop:=False;
    msg.Params:= FMsg^.Params;
    Target.Dispatch(msg);
  end;
begin
  if FCurrentWidget=AValue then Exit;

  if Assigned(FCurrentWidget) then
  begin
    SendEnterExitMessage(FPGM_MOUSEEXIT, FCurrentWidget);
  end;

  FCurrentWidget := AValue;

  if Assigned(FCurrentWidget) then
  begin
    SendEnterExitMessage(FPGM_MOUSEENTER, FCurrentWidget);
  end;
end;

procedure TfpgWindowBase.MsgResize(var msg: TfpgMessageRec);
var
  NewSize: TfpgSize;
begin
  NewSize := fpgSize(msg.Params.rect.Width, msg.Params.rect.Height);
  {$IFDEF GDEBUG}
  DebugLn('FPGM_RESIZE to Native Window: Requested Value, Current Value , Message Value');
  PrintSize(FSize);
  PrintSize(FNotifiedSize);
  PrintSize(NewSize);
  {$ENDIF}
  if (NewSize <> FNotifiedSize) {and (NewSize <> FSize)} then
  begin
    FNotifiedSize := NewSize;
    DefaultHandler(msg);
  end;
end;

constructor TfpgWindowBase.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FMouseCursor := mcDefault;
  FMouseCursorIsDirty := False;
  FWindowState := wsNormal;
  FDropableWidgets := TFPList.Create;
  FWindowAttributes := [waSizeable];
end;

destructor TfpgWindowBase.Destroy;
begin
  ReleaseWindowHandle;
  FDropableWidgets.Free;
  inherited Destroy;
end;

procedure TfpgWindowBase.AfterConstruction;
begin
  inherited AfterConstruction;
  { There is a neater way by using RTTI to set default property values all
    automatically. No need to duplicate the efforts and manually set the
    property default values in the constructor. This code is now the same for
    each TfpgWindowBase descendant (which includes GUI widgets) }
//  SetDefaults(self);
end;

type
  TfpgWindowHack = class(TfpgWindow);

procedure TfpgWindowBase.SetWindowParameters;
begin
  if PrimaryWidget is TfpgWindow then
    TfpgWindowHack(PrimaryWidget).SetWindowParameters;
end;

function TfpgWindowBase.BackingScale: Integer;
begin
  Result := 1;
end;

function TfpgWindowBase.Right: TfpgCoord;
begin
  Result := FPosition.X + FSize.W - 1;
end;

function TfpgWindowBase.Bottom: TfpgCoord;
begin
  Result := FPosition.Y + FSize.H - 1;
end;

procedure TfpgWindowBase.UpdateWindowPosition;
begin
  DoUpdateWindowPosition;
end;

procedure TfpgWindowBase.UpdateWindowPosition(ALeft, ATop, AWidth, AHeight: Integer);
begin
  FPosition := fpgPoint(ALeft, ATop);
  FSize := fpgSize(AWidth, AHeight);
  UpdateWindowPosition;
end;

procedure TfpgWindowBase.MoveWindow(const x: TfpgCoord; const y: TfpgCoord);
begin
  FPosition := fpgPoint(x, y);
  DoMoveWindow(x, y);
end;

function TfpgWindowBase.WindowToScreen(ASource: TfpgWindowBase; const AScreenPos: TPoint): TPoint;
begin
  Result := DoWindowToScreen(ASource, AScreenPos);
end;

function TfpgWindowBase.GetClientRect: TfpgRect;
begin
  Result.SetRect(0, 0, Width, Height);
end;

function TfpgWindowBase.GetBoundsRect: TfpgRect;
begin
  Result.SetRect(Left, Top, Width+1, Height+1);
end;

procedure TfpgWindowBase.SetFullscreen(AValue: Boolean);
begin
  if AValue then
    Include(FWindowAttributes, waFullScreen)
  else
    Exclude(FWindowAttributes, waFullScreen);
  // now decendants must override this and implement the actualy fullscreen part
end;

procedure TfpgWindowBase.SetWindowVisible(AValue: Boolean);
begin
  DoSetWindowVisible(AValue);
end;

{ TfpgCanvasBase }

procedure TfpgCanvasBase.SetInterpolation(const AValue: TfpgCustomInterpolation);
begin
  FInterpolation.Free;
  FInterpolation := AValue;
end;

function TfpgCanvasBase.GetWidgetWindowRect: TfpgRect;
var
  ParentsRect: TfpgRect;
  ParentsRectSet: Boolean = False;
begin
  // This gets the widgets rect inside the native window and intersects with its
  // parent, resulting in the smallest cliprect allowed.

  ParentsRect.Clear;
  if not FWidget.HasOwnWindow and (FWidget.Parent <> nil) then
  begin
    ParentsRect := FWidget.Parent.Canvas.GetWidgetWindowRect;
    ParentsRectSet := True;
  end;

  Result.SetRect(FDeltaX, FDeltaY, FWidget.ActualWidth, FWidget.ActualHeight);

  if ParentsRectSet then
    Result.IntersectRect(Result, ParentsRect);
end;

function TfpgCanvasBase.WeAreTopLevelCanvas: Boolean;
begin
  Result := FCanvasTarget = self;
end;

procedure TfpgCanvasBase.AddPutBufferItem(ARect: TfpgRect);
var
  n: PfpgRect;
begin
  n := new(PfpgRect);
  n^ := ARect;

  if not Assigned(FPutBufferQueue) then
    FPutBufferQueue := TFPList.Create;

  FPutBufferQueue.Add(n);
end;

function TfpgCanvasBase.GetPutBufferItem: PfpgRect;
begin
  Result := nil;
  if FPutBufferQueue = nil then
    Exit; // ==>

  Result := PfpgRect(FPutBufferQueue.Items[FPutBufferQueue.Count-1]);
  FPutBufferQueue.Delete(FPutBufferQueue.Count-1);

  if FPutBufferQueue.Count = 0 then
    FreeAndNil(FPutBufferQueue);
end;

procedure TfpgCanvasBase.DoGetWinRect(out r: TfpgRect);
begin
  r.SetRect(0, 0, FWidget.ActualWidth, FWidget.ActualHeight);
end;

constructor TfpgCanvasBase.Create(awidget: TfpgWidgetBase);
begin
  FWidget := awidget;
  FFont := nil;
end;

destructor TfpgCanvasBase.Destroy;
begin
  FOwnedFont := nil;  // Reference-counted, will be freed automatically
  FInterpolation.Free;
  inherited Destroy;
end;

procedure TfpgCanvasBase.DrawRectangle(x, y, w, h: TfpgCoord);
begin
  DoDrawRectangle(x, y, w, h);
end;

procedure TfpgCanvasBase.DrawRectangle(r: TfpgRect);
begin
  DoDrawRectangle(r.Left, r.Top, r.Width, r.Height);
end;

procedure TfpgCanvasBase.DrawLine(x1, y1, x2, y2: TfpgCoord);
begin
  DoDrawLine(x1, y1, x2, y2);
end;

procedure TfpgCanvasBase.DrawLineClipped(var x1, y1, x2, y2: TfpgCoord;
  const AClipRect: TfpgRect);
var
  OutOfRegion: boolean;
begin
  ClipLine(X1, Y1, X2, Y2, AClipRect, OutOfRegion);
  if not OutOfRegion then
    DrawLine(X1, Y1, X2, Y2);                { Draw the new line!            }
end;

{ DrawLineClipped - This procedure clips a line to the AClipRect boundaries and
 then calls the DrawLine procedure with the clipped coordinates.  If the line
 lies completely outside of the clip boundary, then the Line routine is not
 called.  This procedure uses the well known Cohen-Sutherland line clipping
 algorithm to clip each coordinate.

 Use this if you did not what to change the Canvas.ClipRegion for some reason.
 For a detailed explanation see:
   http://www.nondot.org/~sabre/graphpro/line6.html                           }
procedure TfpgCanvasBase.ClipLine(var x1, y1, x2, y2: TfpgCoord;
  const AClipRect: TfpgRect; out FallsOutsideRegion: Boolean);
CONST
  CodeBottom = 1; CodeTop    = 2;             { BitFields for output codes }
  CodeLeft   = 4; CodeRight  = 8;

  FUNCTION CompOutCode(X, Y : INTEGER) : integer;  { Nested function }
  VAR Code : integer;
  BEGIN
    Code := 0;
    IF      Y > AClipRect.Bottom THEN Code := CodeBottom
    ELSE IF Y < AClipRect.Top THEN Code := CodeTop;
    IF      X > AClipRect.Right THEN Code := Code+CodeRight
    ELSE IF X < AClipRect.Left THEN Code := Code+CodeLeft;
    Result := Code;
  END;

VAR
  OutCode0,         { The code of the first endpoint  }
  OutCode1,         { The code of the second endpoint }
  OutCodeOut : integer;
  X, Y : INTEGER;
BEGIN
  FallsOutsideRegion := False;
  OutCode0 := CompOutCode(X1, Y1);            { Compute the original codes   }
  OutCode1 := CompOutCode(X2, Y2);

  WHILE (OutCode0 <> 0) OR (OutCode1 <> 0) DO { While not Trivially Accepted }
  BEGIN
    IF (OutCode0 AND OutCode1) <> 0 THEN      { Trivial Reject }
    begin
      FallsOutsideRegion := True;
      Exit;   //==>
    end
    ELSE
    BEGIN        { Failed both tests, so calculate the line segment to clip }
      IF OutCode0 > 0 THEN
        OutCodeOut := OutCode0    { Clip the first point }
      ELSE
        OutCodeOut := OutCode1;   { Clip the last point  }

      IF (OutCodeOut AND CodeBottom) = CodeBottom THEN
      BEGIN               { Clip the line to the bottom of the viewport     }
        Y := AClipRect.Bottom;
        X := X1+LONGINT(X2-X1)*LONGINT(Y-Y1) DIV (Y2 - Y1);
      END
      ELSE IF (OutCodeOut AND CodeTop) = CodeTop THEN
      BEGIN               { Clip the line to the top of the viewport        }
        Y := AClipRect.Top;
        X := X1+LONGINT(X2-X1)*LONGINT(Y-Y1) DIV (Y2 - Y1);
      END
      ELSE IF (OutCodeOut AND CodeRight) = CodeRight THEN
      BEGIN               { Clip the line to the right edge of the viewport }
        X := AClipRect.Right;
        Y := Y1+LONGINT(Y2-Y1)*LONGINT(X-X1) DIV (X2-X1);
      END
      ELSE IF (OutCodeOut AND CodeLeft) = CodeLeft THEN
      BEGIN               { Clip the line to the left edge of the viewport  }
        X := AClipRect.Left;
        Y := Y1+LONGINT(Y2-Y1)*LONGINT(X-X1) DIV (X2-X1);
      END;

      IF (OutCodeOut = OutCode0) THEN       { Modify the first coordinate   }
      BEGIN
        X1 := X; Y1 := Y;                   { Update temporary variables    }
        OutCode0 := CompOutCode(X1, Y1);    { Recalculate the OutCode       }
      END
      ELSE                                  { Modify the second coordinate  }
      BEGIN
        X2 := X; Y2 := Y;                   { Update temporary variables    }
        OutCode1 := CompOutCode(X2, Y2);    { Recalculate the OutCode       }
      END;
    END;
  END;  { while }
end;

procedure TfpgCanvasBase.DrawImage(x, y: TfpgCoord; img: TfpgImageBase);
begin
  if img = nil then
    Exit; //==>
  DrawImagePart(x, y, img, 0, 0, img.Width, img.Height);
end;

procedure TfpgCanvasBase.DrawImagePart(x, y: TfpgCoord; img: TfpgImageBase; xi,
  yi, w, h: integer);
begin
  DoDrawImagePart(x, y, img, xi, yi, w, h);
end;

procedure TfpgCanvasBase.DoBlitImagePart(x, y: TfpgCoord; img: TfpgImageBase; xi, yi, w, h: integer);
begin
  { Default: no fast path available — render through the transparency path. }
  DoDrawImagePart(x, y, img, xi, yi, w, h);
end;

procedure TfpgCanvasBase.DoDrawStretchedImage(x, y: TfpgCoord; img: TfpgImageBase);
begin
  { native backends draw from their own copy of the image data }
  img.UpdateImage;
  DoDrawImagePart(x, y, img, 0, 0, img.Width, img.Height);
end;

procedure TfpgCanvasBase.BlitImage(x, y: TfpgCoord; img: TfpgImageBase);
begin
  if img = nil then
    Exit; //==>
  DoBlitImagePart(x, y, img, 0, 0, img.Width, img.Height);
end;

procedure TfpgCanvasBase.BlitImagePart(x, y: TfpgCoord; img: TfpgImageBase; xi, yi, w, h: integer);
begin
  DoBlitImagePart(x, y, img, xi, yi, w, h);
end;

procedure TfpgCanvasBase.DrawArc(x, y, w, h: TfpgCoord; a1, a2: double);
begin
  DoDrawArc(x, y, w, h, a1, a2);
end;

procedure TfpgCanvasBase.DrawPolygon(const Points: array of TPoint);
begin
  if Length(Points) < 3 then
    exit; { not enough points to draw a polygon }
  DoDrawPolygon(Points);
end;

procedure TfpgCanvasBase.DrawPolyLine(const Points: array of TPoint);
var
  i: integer;
begin
  if Length(Points) < 2 then
    Exit; { not enough points to draw a line }
  for i := Low(Points)+1 to High(Points) do
    DrawLine(Points[i-1].X, Points[i-1].Y, Points[i].X, Points[i].Y);
end;

procedure TfpgCanvasBase.StretchDraw(x, y, w, h: TfpgCoord; ASource: TfpgImageBase);
var
  FreeInterpolation: boolean;
  IP: TfpgCustomInterpolation;
begin
  if (ASource = nil) or (ASource.Width < 1) or (ASource.Height < 1) then
    Exit; //==>
  if (w < 1) or (h < 1) then
    Exit; //==>

  FreeInterpolation := not Assigned(FInterpolation);
  if FreeInterpolation then
  begin
    FreeAndNil(FInterpolation);
    IP := TfpgMitchelInterpolation.Create;
  end
  else
    IP := FInterpolation;

  try
    IP.Initialize(ASource, self);
    IP.Execute(x, y, w, h);
  finally
    if FreeInterpolation then
      IP.Free;
  end;
end;

procedure TfpgCanvasBase.CopyRect(ADest_x, ADest_y: TfpgCoord; ASrcCanvas: TfpgCanvasBase;
  var ASrcRect: TfpgRect);
var
  x, sx, y, sy: TfpgCoord;
begin
  SortRect(ASrcRect);
  // X position of source
  for sx := ASrcRect.Left to ASrcRect.Right do
  begin
    x := ADest_x + (sx - ASrcRect.Left);  // calc dest x
    // Y position of source
    for sy := ASrcRect.Top to ASrcRect.Bottom do
    begin
      y := ADest_y + (sy - ASrcRect.Top); // calc dest y
      Pixels[x, y] := ASrcCanvas.Pixels[sx, sy];
    end;
  end;
end;

procedure TfpgCanvasBase.DrawString(x, y: TfpgCoord; const txt: string);
var
  underline: integer;
  fontdesc: string;
begin
  DoDrawString(x, y, txt);

  { What was not handled: underline }
  if Assigned(Font) then
    fontdesc := Font.FontDesc
  else
    fontdesc := '';

  if Pos('UNDERLINE', UpperCase(fontdesc)) > 0 then
  begin
    underline := (Font.GetDescent() div 2) + 1;
    if underline = 0 then
      underline := 1;
    if underline >= Font.GetDescent() then
      underline := Font.GetDescent() - 1;

    DoSetLineStyle(1, lsSolid);
    DoSetColor(TextColor);
    DoDrawLine(x, y+Font.GetHeight()-underline, x+Font.GetTextWidth(txt), y+Font.GetHeight()-underline);
  end;
end;

procedure TfpgCanvasBase.FillRectangle(x, y, w, h: TfpgCoord);
begin
  DoFillRectangle(x, y, w, h);
end;

procedure TfpgCanvasBase.FillRectangle(r: TfpgRect);
begin
  DoFillRectangle(r.Left, r.Top, r.Width, r.Height);
end;

procedure TfpgCanvasBase.FillTriangle(x1, y1, x2, y2, x3, y3: TfpgCoord);
begin
  DoFillTriangle(x1, y1, x2, y2, x3, y3);
end;

{ aka A Pie shape, not a Chord }
procedure TfpgCanvasBase.FillArc(x, y, w, h: TfpgCoord; a1, a2: double);
begin
  DoFillArc(x, y, w, h, a1, a2);
end;

procedure TfpgCanvasBase.GradientFill(ARect: TfpgRect; AStart, AStop: TfpgColor;
  ADirection: TGradientDirection);
var
  RGBStart: TRGBTriple;
  RGBStop: TRGBTriple;
  RDiff, GDiff, BDiff: Integer;
  count: Integer;
  i: Integer;
  newcolor: TRGBTriple;
begin
  RGBStart := fpgColorToRGBTriple(AStart);
  RGBStop  := fpgColorToRGBTriple(AStop);

  if ADirection = gdVertical then
    count := ARect.Bottom - ARect.Top
  else
    count := ARect.Right - ARect.Left;

  if count < 1 then
    Exit; // there is nothing to paint

  RDiff := RGBStop.Red - RGBStart.Red;
  GDiff := RGBStop.Green - RGBStart.Green;
  BDiff := RGBStop.Blue - RGBStart.Blue;

//  Changing;
  for i := 0 to count do
  begin
    newcolor.Red    := RGBStart.Red + (i * RDiff) div count;
    newcolor.Green  := RGBStart.Green + (i * GDiff) div count;
    newcolor.Blue   := RGBStart.Blue + (i * BDiff) div count;
    newcolor.Alpha  := 255;
    SetColor(RGBTripleTofpgColor(newcolor));

    // We have to overshoot by 1 pixel as DrawLine paints 1 pixel short (by design)
    if ADirection = gdHorizontal then
      DrawLine(ARect.Left+i, ARect.Top, ARect.Left+i, ARect.Bottom+1)
    else
      DrawLine(ARect.Left, ARect.Top+i, ARect.Right+1, ARect.Top+i);
  end;
//  Changed;
end;

procedure TfpgCanvasBase.XORFillRectangle(col: TfpgColor; x, y, w, h: TfpgCoord);
begin
  DoXORFillRectangle(col, x, y, w, h);
end;

procedure TfpgCanvasBase.XORFillRectangle(col: TfpgColor; r: TfpgRect);
begin
  DoXORFillRectangle(col, r.Left, r.Top, r.Width, r.Height);
end;

procedure TfpgCanvasBase.SetClipRect(const ARect: TfpgRect);
begin
  DoSetClipRect(ARect);
end;

function TfpgCanvasBase.GetClipRect: TfpgRect;
begin
  Result := DoGetClipRect;
end;

function TfpgCanvasBase.GetLineWidth: integer;
begin
  Result := FLineWidth;
end;

procedure TfpgCanvasBase.AddClipRect(const ARect: TfpgRect);
begin
  DoAddClipRect(ARect);
end;

procedure TfpgCanvasBase.ClearClipRect;
begin
  DoClearClipRect;
end;

procedure TfpgCanvasBase.Clear(AColor: TfpgColor);
var
  lCol:     TfpgColor;
  lWinRect: TfpgRect;
begin
  lCol := FColor;
  DoSetColor(AColor);
  GetWinRect(lWinRect);
  DoFillRectangle(0, 0, lWinRect.Width, lWinRect.Height);
  DoSetColor(lCol);
end;

procedure TfpgCanvasBase.GetWinRect(out r: TfpgRect);
begin
  DoGetWinRect(r);
end;

procedure TfpgCanvasBase.SetColor(AColor: TfpgColor);
begin
  FColor := AColor;
  DoSetColor(FColor);
end;

procedure TfpgCanvasBase.SetTextColor(AColor: TfpgColor);
begin
  FTextColor := AColor;
  DoSetTextColor(FTextColor);
end;

procedure TfpgCanvasBase.SetLineStyle(AWidth: integer; AStyle: TfpgLineStyle);
begin
  FLineWidth := AWidth;
  FLineStyle := AStyle;
  DoSetLineStyle(FLineWidth, FLineStyle);
end;





// NEW: Overload to accept TfpgFontResourceBase directly
procedure TfpgCanvasBase.SetFont(AFont: TfpgFontResourceBase);
begin
  // Phase 3: TfpgFont wrapper removed, Canvas now works directly with TfpgFontResourceBase

  if FFont = AFont then
    Exit;

  // Release old owned font if it's different
  if AFont <> FOwnedFont then
  begin
    FOwnedFont := nil;  // Reference-counted, will be freed automatically
  end;

  FFont := AFont;
  FOwnedFont := nil;  // Canvas doesn't own fonts passed via SetFont

  DoSetFontRes(AFont);
end;

procedure TfpgCanvasBase.SetFontDefinition(AFontDef: TfpgFontDefinition);
var
  LFont: TfpgFontResourceBase;
begin
  if not Assigned(AFontDef) then
    Exit;

  LFont := fpgApplication.FontManager.GetFont(AFontDef.FontDesc);

  // Canvas will take ownership of this font
  FOwnedFont := LFont;
  SetFont(LFont);
end;

procedure TfpgCanvasBase.BeginDraw;
var
  dx,dy: Integer;
begin
  dx := 0;
  dy := 0;
  // convert our 0,0 position to the position inside the native window
  if FWidget.Window = nil then
    exit;
  FWidget.WidgetToWindow(dx, dy);
  BeginDraw(FWidget.Window.PrimaryWidget.Canvas, dx, dy);
end;

procedure TfpgCanvasBase.BeginDraw(CanvasTarget: TfpgCanvasBase; XDelta, YDelta: Integer);
var
  r: TfpgRect;
begin
  if FBeginDrawCount < 1 then
  begin

    FDeltaX := XDelta;
    FDeltaY := YDelta;

    if CanvasTarget = nil then
      CanvasTarget := Self;

    FCanvasTarget := CanvasTarget;

    if CanvasTarget = Self then
    begin
      if GetBufferAllocated = False then
        DoAllocateBuffer;
    end
    else
    begin
      CanvasTarget.BeginDraw;
    end;

    DoBeginDraw(FWidget, CanvasTarget);

    if GetClipRect.IsUnassigned then
      ClearClipRect//SetClipRect(FWidget.GetClientRect)
    else
    begin
      r.SetRect(0,0, FWidget.ActualWidth, FWidget.ActualHeight);
      SetClipRect(r);
    end;

    SetColor(clText1);
    SetTextColor(clText1);
    SetFont(fpgStyle.GetDefaultFont);
    SetLineStyle(0, lsSolid);

    FBeginDrawCount := 0;
  end;
  Inc(FBeginDrawCount);
end;

function IsfpgRectEmpty(const ARect : TfpgRect) : Boolean;
begin
  Result:=(ARect.Width <= 0) or (ARect.Height <= 0);
end;

function UnionfpgRect(out ARect : TfpgRect;const R1,R2 : TfpgRect) : Boolean;
begin
  ARect:=R1;
  with R2 do
  begin
    if Left < R1.Left then
      ARect.Left:=Left;
    if Top < R1.Top then
      ARect.Top:=Top;
    if Width > R1.Width then
      ARect.Width := Width;
    if Height > R1.Height then
      ARect.Height:= Height;
  end;
  {if IsfpgRectEmpty(ARect) then
  begin
    FillChar(ARect,SizeOf(ARect),0);
    Result:=false;
  end
  else}
    Result:=true;
end;


procedure TfpgCanvasBase.EndDraw(x, y, w, h: TfpgCoord);
begin
  if FBeginDrawCount > 0 then
  begin
    Dec(FBeginDrawCount);
    if FBeginDrawCount = 0 then
    begin
      if FCanvasTarget = Self then
      begin
        DoPutBufferToScreen(x, y, w, h);
      end
      else
      begin
        FWidget.WidgetToWindow(x,y);
        FCanvasTarget.EndDraw(x, y, w, h);
      end;
    end;
  end;  { if }
end;

procedure TfpgCanvasBase.EndDraw(ARect: TfpgRect);
begin
  EndDraw(ARect.Left, ARect.Top, ARect.Width, ARect.Height);
end;

procedure TfpgCanvasBase.EndDraw;
begin
  EndDraw(0, 0, FWidget.ActualWidth, FWidget.ActualHeight);
end;

procedure TfpgCanvasBase.DoRestoreFromBuffer(const ARect: TfpgRect);
begin
  { Default no-op. Backends that support direct buffer blitting override this. }
end;

function TfpgCanvasBase.RestoreFromBuffer(const ARect: TfpgRect): Boolean;
begin
  Result := GetBufferAllocated;
  if Result then
    DoRestoreFromBuffer(ARect);
end;

procedure TfpgCanvasBase.FreeResources;
begin
  DoEndDraw;
  FBeginDrawCount := 0;
end;

function TfpgFontResourceBase.GetCanvasRef: TObject;
begin
  Result := nil;
end;

{ TfpgFontResourceBase }

constructor TfpgFontResourceBase.Create(const afontdesc: string);
begin
  inherited Create;
  FFontDesc := afontdesc;
end;

destructor TfpgFontResourceBase.Destroy;
begin
  // Font manager owns font resources and handles cleanup
  // No need to notify - cache will free fonts when destroyed
  inherited Destroy;
end;

procedure TfpgFontResourceBase.DrawTextToBuffer(ABuf: PByte;
  AStride, ABufW, ABufH, AX, AY: Integer; const AText: string;
  AColor: TfpgColor; AClipX1, AClipY1, AClipX2, AClipY2: Integer);
begin
  { Default no-op: native font resources (X11, GDI) do not render to
    pixel buffers. Override in AggCanvas font resources. }
end;

function TfpgFontResourceBase.GetScaledResource(AScale: Integer): TfpgFontResourceBase;
begin
  Result := Self;
end;


{ TfpgFontDefinition }

constructor TfpgFontDefinition.Create(const AFontDesc: string);
begin
  inherited Create;
  FFontDesc := Trim(AFontDesc);  // Store original (will be replaced with normalized)
  ParseFontDesc;
  BuildNormalizedFontDesc;  // Rebuild FFontDesc in normalized form
end;

procedure TfpgFontDefinition.ParseFontDesc;
var
  cp: integer;
  token: string;
  prop: string;
  propval: string;
begin
  cp := 1;
  FFaceName := '';
  FSize := 10;  // default
  FAttributes := [];
  FAntiAliased := True;  // default

  // Handle empty descriptor - use platform default
  if Trim(FFontDesc) = '' then
  begin
    FFaceName := FPG_DEFAULT_SANS;
    Exit;
  end;

  // Extract face name (everything before '-' or ':')
  while (cp <= Length(FFontDesc)) and (FFontDesc[cp] <> '-') and (FFontDesc[cp] <> ':') do
  begin
    FFaceName := FFaceName + FFontDesc[cp];
    Inc(cp);
  end;

  // Extract size (number after '-')
  if (cp <= Length(FFontDesc)) and (FFontDesc[cp] = '-') then
  begin
    Inc(cp);
    token := '';
    while (cp <= Length(FFontDesc)) and (FFontDesc[cp] >= '0') and (FFontDesc[cp] <= '9') do
    begin
      token := token + FFontDesc[cp];
      Inc(cp);
    end;
    if token <> '' then
      FSize := StrToIntDef(token, 10);
  end;

  // Parse attributes (after ':')
  while cp <= Length(FFontDesc) do
  begin
    if FFontDesc[cp] = ':' then
    begin
      Inc(cp);
      prop := '';
      propval := '';

      // Extract property name
      while (cp <= Length(FFontDesc)) and (FFontDesc[cp] <> '=') and (FFontDesc[cp] <> ':') do
      begin
        prop := prop + LowerCase(FFontDesc[cp]);
        Inc(cp);
      end;

      // Extract property value if present
      if (cp <= Length(FFontDesc)) and (FFontDesc[cp] = '=') then
      begin
        Inc(cp);
        while (cp <= Length(FFontDesc)) and (FFontDesc[cp] <> ':') do
        begin
          propval := propval + LowerCase(FFontDesc[cp]);
          Inc(cp);
        end;
      end;

      // Apply property
      if prop = 'bold' then
        FAttributes := FAttributes + [fpgFontBold]
      else if prop = 'italic' then
        FAttributes := FAttributes + [fpgFontItalic]
      else if prop = 'underline' then
        FAttributes := FAttributes + [fpgFontUnderline]
      else if prop = 'antialias' then
        FAntiAliased := (propval <> 'false');
    end
    else
      Inc(cp);
  end;
end;

function TfpgFontDefinition.NormalizeFaceName(const AFaceName: string): string;
var
  i: integer;
  capitalizeNext: boolean;
begin
  Result := '';
  capitalizeNext := True;

  for i := 1 to Length(AFaceName) do
  begin
    if AFaceName[i] = ' ' then
    begin
      Result := Result + ' ';
      capitalizeNext := True;
    end
    else if capitalizeNext then
    begin
      Result := Result + UpCase(AFaceName[i]);
      capitalizeNext := False;
    end
    else
      Result := Result + LowerCase(AFaceName[i]);
  end;
end;

procedure TfpgFontDefinition.BuildNormalizedFontDesc;
var
  attrList: array[0..2] of string;
  attrCount: integer;
  i, j: integer;
  temp: string;
begin
  // Normalize face name: "arial" -> "Arial", "COURIER NEW" -> "Courier New"
  FFaceName := Trim(NormalizeFaceName(FFaceName));

  // Build normalized descriptor: FaceName-Size:attr1:attr2:...
  FFontDesc := FFaceName + '-' + IntToStr(FSize);

  // Add attributes in sorted order (alphabetical)
  attrCount := 0;

  if fpgFontBold in FAttributes then
  begin
    attrList[attrCount] := 'bold';
    Inc(attrCount);
  end;

  if fpgFontItalic in FAttributes then
  begin
    attrList[attrCount] := 'italic';
    Inc(attrCount);
  end;

  if fpgFontUnderline in FAttributes then
  begin
    attrList[attrCount] := 'underline';
    Inc(attrCount);
  end;

  // Simple bubble sort for consistency (only 3 items max)
  for i := 0 to attrCount - 2 do
    for j := i + 1 to attrCount - 1 do
      if attrList[i] > attrList[j] then
      begin
        temp := attrList[i];
        attrList[i] := attrList[j];
        attrList[j] := temp;
      end;

  // Append sorted attributes
  for i := 0 to attrCount - 1 do
    FFontDesc := FFontDesc + ':' + attrList[i];

  // Add antialiasing if explicitly set to false
  if not FAntiAliased then
    FFontDesc := FFontDesc + ':antialias=false';
end;



{ TfpgCustomInterpolation }

procedure TfpgCustomInterpolation.Initialize(AImage: TfpgImageBase;
  ACanvas: TfpgCanvasBase);
begin
  FImage  := AImage;
  FCanvas := ACanvas;
end;

{ TfpgBaseInterpolation }

type
  TfpgInterpolationContribution = record
    weight: double;
    place: integer;
  end;

{ Scales ALines lines of ASrcCount pixels to lines of ACount pixels. The steps
  are in pixels, so the same code handles rows and columns. The pixels are
  $AARRGGBB values. Colors are weighted by their alpha, otherwise the invisible
  color of transparent pixels would show at the edges. }
procedure TfpgBaseInterpolation.Resample(ASrc, ADest: PLongWord; ACount, ASrcStep,
  ASrcCount, ADestStep, ALines, ASrcLineStep, ADestLineStep: integer;
  AFactor, ASupport: double);
var
  contributions: array of array[0..10] of TfpgInterpolationContribution;
  counts: array of integer;
  i, r, n, line: integer;
  start, stop: integer;
  center, w, density: double;
  al, re, gr, bl: double;
  c, alphas: longword;
  src, dest: PLongWord;
begin
  SetLength(contributions, ACount);
  SetLength(counts, ACount);
  for i := 0 to ACount - 1 do
  begin
    center := i * AFactor;
    start := round(center - ASupport);
    if start < 0 then
      start := 0;
    stop := round(center + ASupport);
    if stop >= ASrcCount then
      stop := ASrcCount - 1;
    density := 0.0;
    n := 0;
    for r := start to stop do
    begin
      w := Filter(r - center);
      if w > 0.0 then
      begin
        contributions[i][n].weight := w;
        contributions[i][n].place := r * ASrcStep;
        density := density + w;
        Inc(n);
      end;
    end;
    if n = 0 then
    begin
      { When enlarging, no pixel may be near enough to have a weight, which
        happens past the center of the last pixel. Use the nearest one. }
      contributions[i][0].weight := 1.0;
      contributions[i][0].place := min(round(center), ASrcCount - 1) * ASrcStep;
      density := 1.0;
      n := 1;
    end;
    counts[i] := n;
    if (density <> 0.0) and (density <> 1.0) then
    begin
      density := 1.0 / density;
      for r := 0 to n - 1 do
        contributions[i][r].weight := contributions[i][r].weight * density;
    end;
  end;

  for line := 0 to ALines - 1 do
  begin
    src := ASrc + line * ASrcLineStep;
    dest := ADest + line * ADestLineStep;
    for i := 0 to ACount - 1 do
    begin
      al := 0.0;
      re := 0.0;
      gr := 0.0;
      bl := 0.0;
      alphas := $FF;
      for r := 0 to counts[i] - 1 do
      begin
        c := src[contributions[i][r].place];
        w := contributions[i][r].weight;
        if (c shr 24) <> $FF then
        begin
          alphas := alphas and (c shr 24);
          w := w * (c shr 24) / 255;
        end;
        al := al + w;
        re := re + w * ((c shr 16) and $FF);
        gr := gr + w * ((c shr 8) and $FF);
        bl := bl + w * (c and $FF);
      end;
      if al <= 0.0 then
        dest^ := 0
      else
      begin
        if alphas <> $FF then
        begin
          re := re / al;
          gr := gr / al;
          bl := bl / al;
        end;
        dest^ := (longword(round(al * 255)) shl 24) or (longword(round(re)) shl 16)
          or (longword(round(gr)) shl 8) or longword(round(bl));
      end;
      Inc(dest, ADestStep);
    end;
  end;
end;

procedure TfpgBaseInterpolation.Execute(x, y, w, h: integer);
var
  src: PLongWord;
  masked: array of longword;
  temp: array of longword;
  stretched: TfpgImageBase;
  row, col, maskLineLen: integer;
  maskRow: PByte;
begin
  if image.ColorDepth <> 32 then
    Exit; //==>

  src := image.ImageData;
  if image.Masked and (image.MaskData <> nil) then
  begin
    { 1 bit per pixel, MSB first, rows padded to 32-bit. Bit = 1 is opaque. }
    SetLength(masked, image.Width * image.Height);
    maskLineLen := ((image.Width + 31) div 32) * 4;
    for row := 0 to image.Height - 1 do
    begin
      maskRow := PByte(image.MaskData) + row * maskLineLen;
      for col := 0 to image.Width - 1 do
      begin
        if maskRow[col shr 3] and ($80 shr (col and 7)) <> 0 then
          masked[row * image.Width + col] := src^ or $FF000000
        else
          masked[row * image.Width + col] := 0;
        Inc(src);
      end;
    end;
    src := @masked[0];
  end;

  xfactor := image.Width / w;
  yfactor := image.Height / h;
  if xfactor > 1.0 then
    xsupport := MaxSupport
  else
    xsupport := xfactor * MaxSupport;
  if yfactor > 1.0 then
    ysupport := MaxSupport
  else
    ysupport := yfactor * MaxSupport;

  stretched := TfpgImage.Create;
  try
    stretched.AllocateImage(32, w, h);
    SetLength(temp, w * image.Height);
    { rows first, then columns }
    Resample(src, @temp[0], w, 1, image.Width, 1,
      image.Height, image.Width, w, xfactor, xsupport);
    Resample(@temp[0], stretched.ImageData, h, w, image.Height, w,
      w, 1, 1, yfactor, ysupport);
    Canvas.DoDrawStretchedImage(x, y, stretched);
  finally
    stretched.Free;
  end;
end;

{ TfpgMitchelInterpolation }

function TfpgMitchelInterpolation.Filter(x: double): double;
const
  B  = (1.0/3.0);
  C  = (1.0/3.0);
  P0 = ((  6.0- 2.0*B       )/6.0);
  P2 = ((-18.0+12.0*B+ 6.0*C)/6.0);
  P3 = (( 12.0- 9.0*B- 6.0*C)/6.0);
  Q0 = ((       8.0*B+24.0*C)/6.0);
  Q1 = ((     -12.0*B-48.0*C)/6.0);
  Q2 = ((       6.0*B+30.0*C)/6.0);
  Q3 = ((     - 1.0*B- 6.0*C)/6.0);
begin
  if (x < -2.0) then
    result := 0.0
  else if (x < -1.0) then
    result := Q0-x*(Q1-x*(Q2-x*Q3))
  else if (x < 0.0) then
    result := P0+x*x*(P2-x*P3)
  else if (x < 1.0) then
    result := P0+x*x*(P2+x*P3)
  else if (x < 2.0) then
    result := Q0+x*(Q1+x*(Q2+x*Q3))
  else
  result := 0.0;
end;

function TfpgMitchelInterpolation.MaxSupport: double;
begin
  result := 2.0;
end;


{ TfpgImageBase }

function TfpgImageBase.GetColor(x, y: TfpgCoord): TfpgColor;
var
  p: Plongword;
begin
  p := FImageData;
  Inc(p, (FWidth * y) + x);
  Result := TfpgColor(p^);
//  write(IntToHex(Result, 6) + ' ');
end;

procedure TfpgImageBase.SetColor(x, y: TfpgCoord; const AValue: TfpgColor);
var
  p: Plongword;
begin
  if (x < 0) or (x >= FWidth) or (y < 0) or (y >= FHeight) then
    Exit;
  p := FImageData;
  Inc(p, (FWidth * y) + x);
  p^ := AValue;
//  write(IntToHex(AValue, 8) + ' ');
end;

constructor TfpgImageBase.Create;
begin
  FWidth      := 0;
  FHeight     := 0;
  FColorDepth := 0;

  FImageData     := nil;
  FImageDataSize := 0;
  FMaskData      := nil;
  FMaskDataSize  := 0;
  FMasked        := False;
  FMaskPoint     := Point(0, 0);
end;

destructor TfpgImageBase.Destroy;
begin
  FreeImage;
  inherited Destroy;
end;

procedure TfpgImageBase.Invert(IncludeMask: Boolean);
var
  p: ^byte;
  n: integer;
begin
  if FImageData = nil then
    Exit; //==>

  p := FImageData;
  for n := 1 to FImageDataSize do
  begin
    p^ := p^ xor $FF;
    Inc(p);
  end;

  if IncludeMask then
  begin
    if FMaskData <> nil then
    begin
      p := FMaskData;
      for n := 1 to FMaskDataSize do
      begin
        p^ := p^ xor $FF;
        Inc(p);
      end;
    end;
  end;
end;

procedure TfpgImageBase.FreeImage;
begin
  if FImageData <> nil then
    FreeMem(FImageData, FImageDataSize);
  FImageData     := nil;
  FImageDataSize := 0;
  if FMaskData <> nil then
    FreeMem(FMaskData, FMaskDataSize);
  FMaskData     := nil;
  FMaskDataSize := 0;
  FMasked       := False;
  FWidth        := 0;
  FHeight       := 0;
  DoFreeImage;
end;

procedure TfpgImageBase.AllocateImage(acolordepth, awidth, aheight: integer);
var
  dww: integer;
begin
  FreeImage;
  FWidth      := awidth;
  FHeight     := aheight;
  FColorDepth := acolordepth;

  // Real bitmap
  if FColorDepth = 1 then
    dww := (awidth + 31) div 32
  else
    dww := FWidth;

  FImageDataSize := dww * FHeight * 4;
  FImageData := nil;
  GetMem(FImageData, FImageDataSize);
  if FImageData = nil then
    raise Exception.Create('Failed to allocate ' + IntToStr(FImageDataSize) + 'bytes of memory for FImageData');
end;

procedure TfpgImageBase.AllocateMask;
var
  dww: integer;
begin
  if (FWidth < 1) or (FHeight < 1) then
    Exit; //==>

  FMasked := True;
  if FMaskData <> nil then
    FreeMem(FMaskData);

  dww           := (FWidth + 31) div 32;
  FMaskDataSize := dww * FHeight * 4;
  GetMem(FMaskData, FMaskDataSize);
end;

procedure TfpgImageBase.CreateMaskFromSample(x, y: TfpgCoord);
var
  p: ^longword;
  c: longword;
  {$ifdef AGGCanvas}
  row, col: integer;
  n: longword;
  {$else}
  pmsk: ^byte;
  linecnt: integer;
  pixelcnt: integer;
  bit: byte;
  msklinelen: integer;
  {$endif}
begin
  if FColorDepth = 1 then
    Exit; //==>

  if (FImageData = nil) then
    Exit; //==>

{$ifdef AGGCanvas}
  p := FImageData;
  if x < 0 then
    Inc(p, FWidth - 1)
  else
    Inc(p, x);
  if y < 0 then
    Inc(p, FWidth * (FHeight - 1))
  else
    Inc(p, FWidth * y);

  c := p^;  // the sample

  for row := 0 to FHeight-1 do
  begin
    for col := 0 to FWidth-1 do
    begin
      n := PLongWord(FImageData)[row * FWidth + col];
      if n = c then
        { set Alpha value 100% transparent }
        PLongWord(FImageData)[row * FWidth + col] := n and $00FFFFFF;
    end;
  end;

{$else}

  AllocateMask;
  FMaskPoint := Point(x, y);

  p := FImageData;
  if x < 0 then
    Inc(p, FWidth - 1)
  else
    Inc(p, x);
  if y < 0 then
    Inc(p, FWidth * (FHeight - 1))
  else
    Inc(p, FWidth * y);

  c := p^;  // the sample

  msklinelen := FWidth div 32;
  if (FWidth and $1F) > 0 then
    Inc(msklinelen);

  msklinelen := msklinelen shl 2;

  p       := FImageData;
  linecnt := 0;

  repeat
    pixelcnt := 0;
    bit      := $80;
    pmsk     := FMaskData;
    Inc(pmsk, linecnt * msklinelen);

    repeat
      if bit = $80 then
        pmsk^ := 0;

      if p^ <> c then
        pmsk^ := pmsk^ or bit;

      Inc(p);
      Inc(pixelcnt);

      if bit = 1 then
      begin
        bit := $80;
        Inc(pmsk);
      end
      else
        bit := bit shr 1;
    until pixelcnt >= FWidth;

    Inc(linecnt);
  until linecnt >= FHeight;
{$endif}
end;

procedure TfpgImageBase.UpdateImage;
begin
  if FImageData <> nil then
    DoInitImage(FColorDepth, FWidth, FHeight, FImageData);

  if FMaskData <> nil then
    DoInitImageMask(FWidth, FHeight, FMaskData);
end;

{ TfpgApplicationBase }

function TfpgApplicationBase.GetTopModalForm: TfpgWidgetBase;
begin
  Result := nil;
  if (FModalFormStack <> nil) and (FModalFormStack.Count > 0) then
    Result := TfpgWidgetBase(FModalFormStack.Items[FModalFormStack.Count-1]);
end;

function TfpgApplicationBase.GetHelpFile: TfpgString;
begin
  Result := FHelpFile;
  //if Result = '' then
  //begin
    { TODO : Should we extend this to try the <applicationname>.inf as a help file? }
  //end;
end;

function TfpgApplicationBase.GetCmdLineParamsInterface: ICmdLineParams;
begin
  if not Assigned(FCmdLineParams) then
    FCmdLineParams := TfpgCmdLineParams.Create;
  Result := FCmdLineParams;
end;

function TfpgApplicationBase.GetHelpViewer: TfpgString;
var
  ext: TfpgString;
begin
  // Default location is in same directory as current running application
  // This location might change in the future.
  ext := fpgExtractFileExt(ParamStr(0));
  Result := fpgExtractFilePath(ParamStr(0)) + FPG_HELPVIEWER + ext;
end;

constructor TfpgApplicationBase.Create(const AParams: string);
begin
  inherited Create(nil);
  FModalFormStack := TList.Create;
  FCritSect := TCriticalSection.Create;
  FHelpKey := keyF1;
  FHelpType := htContext;
  FDesignedDPI := 96;
  FIsInitialized := False;
  AppIcon := 'stdimg.windowicon';
end;

destructor TfpgApplicationBase.Destroy;
begin
  FCritSect.Free;
  FCmdLineParams := nil;
  inherited Destroy;
end;

function TfpgApplicationBase.GetFormCount: integer;
begin
  Result := ComponentCount;
end;

function TfpgApplicationBase.GetForm(Index: Integer): TfpgWidgetBase;
begin
  Result := TfpgWidgetBase(Components[Index]);
end;

function TfpgApplicationBase.GetFontFaceList: TStringList;
begin
  Result := DoGetFontFaceList;
end;

procedure TfpgApplicationBase.PushModalForm(AForm: TfpgWidgetBase);
var
  StackIndex: Integer;
begin
  if FModalFormStack = nil then
    Exit;
  StackIndex := FModalFormStack.IndexOf(AForm);
  if StackIndex = -1 then
    FModalFormStack.Add(AForm)
  //else move to top of stack?
end;

procedure TfpgApplicationBase.PopModalForm;
begin
  if FModalFormStack = nil then
    Exit;
  if FModalFormStack.Count > 0 then
    FModalFormStack.Delete(FModalFormStack.Count-1);
end;

function TfpgApplicationBase.PrevModalForm: TfpgWindowBase;
begin
  Result := nil;
  if FModalFormStack = nil then
    Exit;
  if FModalFormStack.Count < 2 then
    Exit;

  Result := TfpgWindowBase(FModalFormStack.Items[FModalFormStack.Count-2]);
end;

function TfpgApplicationBase.RemoveWindowFromModalStack (AForm: TfpgWidgetBase): Integer;
begin
  Result := FModalFormStack.Remove(AForm);
end;

procedure TfpgApplicationBase.CreateForm(InstanceClass: TComponentClass; out Reference);
var
  Instance: TComponent;
  ok: boolean;
  AForm: TfpgForm;
begin
  // Allocate the instance, without calling the constructor
  Instance := TComponent(InstanceClass.NewInstance);
  // set the Reference before the constructor is called, so that
  // events and constructors can refer to it
  TComponent(Reference) := Instance;

  ok:=false;
  try
    Instance.Create(Self);
    ok:=true;
  finally
    if not ok then
    begin
      TComponent(Reference) := nil;
    end;
  end;

  if (Instance is TfpgForm) then
  begin
    AForm := TfpgForm(Instance);
    if FMainForm = nil then
      FMainForm := AForm;
  end;
end;

function TfpgApplicationBase.GetFormByClassName(const AClassName: string): TfpgWidgetBase;
var
  i: integer;
begin
  Result := nil;
  for i := 0 to FormCount-1 do
  begin
    if Forms[i].ClassName = AClassName then
    begin
      Result := Forms[i];
      break;
    end;
  end;
end;

function TfpgApplicationBase.GetFormByName(const AName: string): TfpgWidgetBase;
var
  i: integer;
begin
  Result := nil;
  for i := 0 to FormCount-1 do
  begin
    if Forms[i].Name = AName then
    begin
      Result := Forms[i];
      break;
    end;
  end;
end;

procedure TfpgApplicationBase.Terminate;
var
  i: integer;
begin
  // make sure all forms are closed before main form
  for i := FormCount - 1 downto 0 do
    if Forms[i] <> MainForm then
      fpgSendMessage(Self, Forms[i], FPGM_CLOSE); // SendMessage waits for it to complete. Post doesn't.
  Terminated := True;
end;

procedure TfpgApplicationBase.Lock;
begin
  FCritSect.Enter;
end;

procedure TfpgApplicationBase.Unlock;
begin
  FCritSect.Leave;
end;

procedure TfpgApplicationBase.WakeMainThread;
begin
  if FWakeChannel <> nil then
    FWakeChannel.Signal;
end;

procedure TfpgApplicationBase.InvokeHelp;
begin
  { TODO -oGraeme -cHelp System : We should probably try ActiveForm and ActiveWidget help first. }
  if HelpType = htKeyword then
    KeywordHelp(HelpKeyword)
  else
    ContextHelp(HelpContext);
end;

function TfpgApplicationBase.ContextHelp(const AHelpContext: THelpContext): Boolean;
var
  lParams: array of TfpgString;
begin
  Result := False;
  if fpgExtractFilePath(GetHelpViewer) = '' then
  begin
    // do nothing - we are hoping docview is in the system PATH
  end
  else if not fpgFileExists(GetHelpViewer) then
    raise EfpGUIUserFeedbackException.Create(rsFailedToFindHelpViewer);

  if fpgFileExists(HelpFile) then
  begin
    if AHelpContext > 0 then
    begin
      SetLength(lParams, 3);
      lParams[0] := HelpFile;
      lParams[1] := '-n';
      lParams[2] := IntToStr(AHelpContext);
    end
    else
    begin
      SetLength(lParams, 1);
      lParams[0] := HelpFile;
    end;
  end;
  Result := True;
  fpgSpawnDetached(GetHelpViewer, lParams);
end;

function TfpgApplicationBase.KeywordHelp(const AHelpKeyword: string): Boolean;
var
  lParams: array of TfpgString;
begin
  Result := False;
  if fpgExtractFilePath(GetHelpViewer) = '' then
  begin
    // do nothing - we are hoping docview is in the system PATH
  end
  else if not fpgFileExists(GetHelpViewer) then
    raise EfpGUIUserFeedbackException.Create(rsFailedToFindHelpViewer);

  if fpgFileExists(HelpFile) then
  begin
    SetLength(lParams, 3);
    lParams[0] := HelpFile;
    lParams[1] := '-s';
    lParams[2] := AHelpKeyword;
  end;
  Result := True;
  fpgSpawnDetached(GetHelpViewer, lParams);
end;

{ TfpgClipboardBase }

constructor TfpgClipboardBase.Create;
begin
  inherited Create;
  InitClipboard;
end;

// Helper functions for TFileEntry and TfpgFileListBase
function StringMatches(const astr, apat: string): boolean;
var
  lRegex: TRegExpr;
  s: string;
begin
  lRegex := TRegExpr.Create;
  try
    lRegex.ModifierI := True;

    // replace single '?' with a regex equivalent (any single character except path delimiters)
    s := StringReplace(apat, '?', '[^\\/]', [rfReplaceAll]);
    // replace literal '.' with an escaped regex version
    s := StringReplace(s, '.', '\.', [rfReplaceAll]);
    // replace single '*' with a regex equivalent (matches any characters zero or more times)
    s := StringReplace(s, '*', '.*', [rfReplaceAll]);
    // tell regex that expression must match from begining of line to end of line
    s := '^' + s + '$';

    lRegex.Expression := s;
    result := lRegex.Exec(astr);
  finally
    lRegex.Free;
  end;
end;

// multiple patterns separated with ;
function FileNameMatches(const astr, apats: string): boolean;
var
  cpat: string;
  p: integer;
  s: string;
begin
  result := False;
  s := apats;
  repeat
    cpat := '';
    p := pos(';',s);
    if p > 0 then
    begin
      cpat := copy(s, 1, p-1);
      delete(s, 1, p);
    end
    else
    begin
      cpat := s;
      s := '';
    end;  { if/else }
    cpat := trim(cpat);
    if cpat <> '' then
      result := StringMatches(astr, cpat);
  until result or (cpat = '');
end;

{ TFileEntry }

constructor TFileEntry.Create;
begin
  {FAttributes := 0;
  FMode := 0;}
  FAttrString := '';
  FModeString := '';
  FSize := 0;
  FIsLink := False;
  FIsExecutable := false;
  FEntryType := etFile;
end;

{ TfpgFileListBase }

procedure TfpgFileListBase.AddEntry(sr: TSearchRec);
var
  e: TFileEntry;
begin
  e := InitializeEntry(sr);
  if Assigned(e) then
    FEntries.Add(e);
end;

function TfpgFileListBase.HasAttrib(fileAttrib, testAttrib: Integer): Boolean;
begin
  { HasAttrib() tests whether or not a file (with attributes fileAttrib) has the
  testAttrib attribute bit set. }
  Result := (fileAttrib and testAttrib) <> 0;
end;

function TfpgFileListBase.GetEntry(i: integer): TFileEntry;
begin
  if (i < 0) or (i > FEntries.Count-1) then
    Result := nil
  else
    Result := TFileEntry(FEntries[i]);
end;

function TfpgFileListBase.InitializeEntry(sr: TSearchRec): TFileEntry;
var
  e: TFileEntry;
begin
  e := TFileEntry.Create;
  e.Name        := sr.Name;
  e.Extension   := fpgExtractFileExt(e.Name);
  e.Size        := sr.Size;
  // e.Attributes  := sr.Attr; // this is incorrect and needs to improve!
  e.ModTime     := FileDateToDateTime(sr.Time);

  if HasAttrib(sr.Attr, faDirectory) then
    e.EntryType := etDir
  else
    e.EntryType := etFile;

  if (e.Name = '.') or
     ((e.Name = '..') and (FDirectoryName = '/')) or
     (not FShowHidden and (Copy(e.Name, 1, 1) = '.') and (Copy(e.Name, 2, 1) <> '.')) or
//       (not FShowHidden and HasAttrib(sr.Attr, faHidden)) or
     ((e.EntryType = etFile) and not FileNameMatches(e.Name, FFileMask)) then
  begin
    // do not add this entry
    e.Free;
    Result := nil;
  end else
    Result := e;
end;

procedure TfpgFileListBase.PopulateSpecialDirs(const aDirectory: TfpgString);
{Sets up FSpecialDirs list}
var
  i, n, sp: integer;
begin
  // FSpecialDirs under Windows will be all available drive letters.
  // FSpecialDirs under Linux is the root (/)

  // find insert position in FSpecialDirs where we can insert all parts
  // of aDirectory.
  i := 0;
  // We have to use UpperCase() because under Windows aDirectory's drive
  // letter could be lower case, but Win API returns initial drive letters
  // in upper case, so the second test could never be false causing
  // Index out of bounds error further down.
  while (i < FSpecialDirs.Count)
    and (UpperCase(FSpecialDirs.Strings[i][1]) < UpperCase(aDirectory[1])) do
      Inc(i);

  sp := Pos(DirectorySeparator, aDirectory) + 1;
  n := sp;
  while n < Length(aDirectory) do
  begin
    if aDirectory[n] = DirectorySeparator then
    begin
      Inc(i);
      FSpecialDirs.Insert(i, Copy(aDirectory, 1, n-1));
    end;
    Inc(n);
  end;

  if (n > sp) then
  begin
    Inc(i);
    FSpecialDirs.Insert(i, ExcludeTrailingPathDelimiter(aDirectory))
  end;

  FCurrentSpecialDir := i;
end;

constructor TfpgFileListBase.Create;
begin
  FEntries := TList.Create;
  FFileMask :=  AllFilesMask;
  FDirectoryName := '';
  FSpecialDirs := TStringList.Create;
  FSearchMode := smAny;
end;

destructor TfpgFileListBase.Destroy;
begin
  Clear;
  FSpecialDirs.Free;
  FEntries.Free;
  inherited Destroy;
end;

function TfpgFileListBase.Count: integer;
begin
  Result := FEntries.Count;
end;

function TfpgFileListBase.CurrentSpecialDir: integer;
begin
  Result := FCurrentSpecialDir;
end;

function TfpgFileListBase.ReadDirectory(const aDirectory: TfpgString = ''): boolean;
var
  SearchRec: TSearchRec;
  dir: TfpgString; //  to prevent FDirectoryName from having incorrect value
begin
  Result:=False;
  // default parameter value is current directory
  if aDirectory <> '' then
    dir := fpgExpandFileName(aDirectory)
  else
    dir := fpgGetCurrentDir;

  // vvzh: now we have to use SetCurrentDir in order to make ExpandFileName work
  if not fpgSetCurrentDir(dir) then
    Exit; //==>

  // Add PathDelim to end if it doesn't yet exist
  FDirectoryName := IncludeTrailingPathDelimiter(dir);
  PopulateSpecialDirs(FDirectoryName);

  Clear;
  try
    // The extra 'or' includes Normal attribute files under Windows. faAnyFile doesn't return those.
    // Reported to FPC as bug 9440 in Mantis.
    if fpgFindFirst(FDirectoryName + AllFilesMask, faAnyFile or $00000080, SearchRec) = 0 then
    begin
      repeat
        if (FSearchMode=smAny) or
           ((FSearchMode=smFiles) and (not HasAttrib(SearchRec.Attr, faDirectory))) or
           ((FSearchMode=smDirs) and HasAttrib(SearchRec.Attr, faDirectory))
        then
          AddEntry(SearchRec);
      until fpgFindNext(SearchRec) <> 0;
    end;
    Result:=True;
  finally
    SysUtils.FindClose(SearchRec);
  end;
end;

procedure TfpgFileListBase.Clear;
var
  n: integer;
begin
  for n := 0 to FEntries.Count-1 do
    TFileEntry(FEntries[n]).Free;
  FEntries.Clear;
end;

procedure TfpgFileListBase.Sort(AOrder: TFileListSortOrder);
var
  newl: TList;
  n: integer;
  i: integer;
  e: TFileEntry;

  function IsBefore(newitem, item: TFileEntry): boolean;
  begin
    if (newitem.EntryType = etDir) and (item.EntryType <> etDir) then
    begin
      result := true;
    end
    else if (newitem.EntryType <> etDir) and (item.EntryType = etDir) then
    begin
      result := false;
    end
    else if (newitem.EntryType = etDir) and (newitem.Name = '..') then
    begin
      result := true;
    end
    else if (item.EntryType = etDir) and (item.Name = '..') then
    begin
      result := false;
    end
    else
      case AOrder of
        soFileName   : result := UpperCase(newitem.Name) < UpperCase(item.Name);
        soCSFileName : result := newitem.Name < item.Name;
        soFileExt    : result := UpperCase(newitem.Extension+' '+newitem.Name) < UpperCase(item.Extension+' '+item.Name);
        soSize       : result := newitem.size < item.size;
        soTime       : result := newitem.modtime < item.modtime;
      else
        result := False;
      end;
  end;

begin
  newl := TList.Create;
  for n := 0 to FEntries.Count-1 do
  begin
    e := TFileEntry(FEntries[n]);
    i := 0;
    while (i < newl.Count) and not IsBefore(e,TFileEntry(newl[i])) do inc(i);
    newl.Insert(i,e);
  end;
  FEntries.Free;
  FEntries := newl;
end;

{ TfpgComponent }

procedure TfpgComponent.SetHelpContext(const AValue: THelpContext);
begin
  if not (csLoading in ComponentState) then
    FHelpType := htContext;
  if FHelpContext = AValue then
    Exit; //==>
  FHelpContext := AValue;
end;

procedure TfpgComponent.SetHelpKeyword(const AValue: TfpgString);
begin
  if not (csLoading in ComponentState) then
    FHelpType := htKeyword;
  if FHelpKeyword = AValue then
    Exit; //==>
  FHelpKeyword := AValue;
end;

constructor TfpgComponent.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FHelpType     := htKeyword;
  FHelpContext  := 0;
  FHelpKeyword  := '';
  FTagPointer   := nil;
end;

{ TfpgMimeDataItem }

constructor TfpgMimeDataItem.Create(const AFormat: TfpgString; const AData: variant);
begin
  inherited Create;
  format := AFormat;
  data := AData;
end;


{ TfpgMimeDataBase }

function TfpgMimeDataBase.Geturls: TList;
begin
  { TODO: We should only return data related to MIME type:  text/uri-list }
  Result := nil;
end;

procedure TfpgMimeDataBase.SetObject(AMimeType: String; AValue: TObject);
var
  i: integer;
  r: TfpgMimeDataItem;
begin
  if AMimeType = '' then
    AMimeType:=MIME_OBJECT;
  { remove existing MIME_OBJECT first }
  for i := Count-1 downto 0 do
  begin
    r := Items[i];
    if r.format = AMimeType then
    begin
      FDataList.Remove(r);
      break;
    end;
  end;
  { now add new structure }
  r := TfpgMimeDataItem.Create(AMimeType, PtrUInt(AValue));
  FDataList.Add(r);
end;

function TfpgMimeDataBase.GetItem(AIndex: Integer): TfpgMimeDataItem;
begin
  Result := TfpgMimeDataItem(FDataList[AIndex]);
end;

function TfpgMimeDataBase.GetObject(AMimeType: String): TObject;
var
  i: integer;
  o: TObject;
begin
  Result := nil;
  if AMimeType = '' then
    AMimeType := MIME_OBJECT;
  for i := 0 to Count-1 do
  begin
    if Items[i].format = AMimeType then
    begin
      o := TObject(PtrUInt(Items[i].data));
      Result := o;
      break;
    end;
  end;
end;

procedure TfpgMimeDataBase.Seturls(const AValue: TList);
begin
  if AValue = nil then
    raise Exception.Create('Source URI list must not be nil');

  if Assigned(FUrlList) then
    FUrlList.Free;

  { We take ownership of AValue. Can we do this? }
  FUrlList := AValue;
//  FFormats.Clear;
//  Formats.Add('text/uri-list');
end;

function TfpgMimeDataBase.GetText: TfpgString;
var
  i: integer;
  s: string;
begin
  { TODO: if no text/plain, but we have HTML, we must strip all tags and return that }
  for i := 0 to Count-1 do
  begin
    if Items[i].format = MIME_TEXT_PLAIN then
    begin
      s := Items[i].data;
      Result := s;
      break;
    end;
  end;
end;

procedure TfpgMimeDataBase.SetText(const AValue: TfpgString);
var
  i: integer;
  r: TfpgMimeDataItem;
begin
  { remove existing 'text/plain' first }
  for i := Count-1 downto 0 do
  begin
    r := Items[i];
    if r.format = MIME_TEXT_PLAIN then
    begin
      FDataList.Remove(r);
      break;
    end;
  end;
  { now add new structure }
  r := TfpgMimeDataItem.Create(MIME_TEXT_PLAIN, AValue);
  FDataList.Add(r);
end;

function TfpgMimeDataBase.GetHTML: TfpgString;
var
  i: integer;
  s: string;
begin
  { TODO: if data was HTML, we must strip all tags - regex will make this easy }
  for i := 0 to Count-1 do
  begin
    if Items[i].format = MIME_TEXT_HTML then
    begin
      s := Items[i].data;
      Result := s;
      break;
    end;
  end;
end;

procedure TfpgMimeDataBase.SetHTML(const AValue: TfpgString);
var
  i: integer;
  r: TfpgMimeDataItem;
begin
  { remove existing 'text/html' first }
  for i := Count-1 downto 0 do
  begin
    r := Items[i];
    if r.format = MIME_TEXT_HTML then
    begin
      FDataList.Remove(r);
      break;
    end;
  end;
  { now add new structure }
  r := TfpgMimeDataItem.Create(MIME_TEXT_HTML, AValue);
  FDataList.Add(r);
end;

function TfpgMimeDataBase.GetCount: integer;
begin
  Result := FDataList.Count;
end;

constructor TfpgMimeDataBase.Create;
begin
  inherited Create;
  FDataList := TObjectList.Create;
end;

destructor TfpgMimeDataBase.Destroy;
begin
  FDataList.Free;
  inherited Destroy;
end;

procedure TfpgMimeDataBase.Clear;
begin
  FUrlList.Clear;
  FDataList.Clear;
end;

function TfpgMimeDataBase.HasFormat(const AMimeType: TfpgString): boolean;
var
  i: integer;
begin
  Result := False;
  for i := 0 to Count-1 do
  begin
    Result := Items[i].format = AMimeType;
    if Result then
      break;
  end;
end;

function TfpgMimeDataBase.Formats: TStrings;
var
  i: integer;
  s: string;
begin
  if Count = 0 then
    Result := nil
  else
  begin
    Result := TStringList.Create;
    for i := 0 to Count-1 do
    begin
      s := Items[i].format;
      Result.Add(s);
    end;
  end;
end;

function TfpgMimeDataBase.GetData(const AMimeType: TfpgString): Variant;
var
  i: integer;
begin
  for i := 0 to Count-1 do
  begin
    if Items[i].format = AMimeType then
    begin
      Result := Items[i].data;
      break;
    end;
  end;
end;

procedure TfpgMimeDataBase.SetData(const AMimeType: TfpgString; const AData: Variant);
var
  i: integer;
  r: TfpgMimeDataItem;
begin
  { remove existing mime type first }
  for i := Count-1 downto 0 do
  begin
    r := Items[i];
    if r.format = AMimeType then
    begin
      FDataList.Remove(r);
      break;
    end;
  end;
  { now add new structure }
  r := TfpgMimeDataItem.Create(AMimeType, AData);
  FDataList.Add(r);
end;


{ TfpgDragBase }

constructor TfpgDragBase.Create(ASource: TfpgWidgetBase);
begin
  inherited Create;
  FDragging := False;
  FSource := ASource;
end;

destructor TfpgDragBase.Destroy;
begin
  FMimeData.Free;
  inherited Destroy;
end;

function TfpgDragBase.GetSource: TfpgWidgetBase;
begin
  Result := FSource;
end;


{ TfpgBaseTimer }

procedure TfpgBaseTimer.SetInterval(const AValue: integer);
begin
  FInterval := AValue;
  FNextAlarm := GetTickCount64 + QWord(FInterval);
end;

procedure TfpgBaseTimer.SetEnabled(const AValue: boolean);
begin
  if AValue and (FInterval <= 0) then
     Exit;
  if (not FEnabled) and AValue then
    FNextAlarm := GetTickCount64 + QWord(Interval);
  FEnabled := AValue;
end;

constructor TfpgBaseTimer.Create(AInterval: integer);
begin
  inherited Create;
  FInterval := AInterval;
  FEnabled  := False;
  OnTimer   := nil;
end;

destructor TfpgBaseTimer.Destroy;
begin
  Enabled := False;
  inherited Destroy;
end;

procedure TfpgBaseTimer.CheckAlarm(ACurrentTime: QWord);
begin
  if not FEnabled then
    Exit; //==>

  if FNextAlarm <= ACurrentTime then
  begin
    // set the next alarm point
    if Interval > 0 then
      while FNextAlarm <= ACurrentTime do
        FNextAlarm += QWord(Interval);

    if Assigned(FOnTimer) then
      FOnTimer(self);
  end;
end;

procedure TfpgBaseTimer.Reset;
begin
  Enabled := False;
  Enabled := True;
end;

procedure TfpgBaseTimer.Pause(ASeconds: integer);
begin
  if Enabled then
  begin
    FNextAlarm := GetTickCount64 + QWord(ASeconds) * 1000;
  end;
end;



end.

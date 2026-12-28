{
    This unit is part of the fpGUI Toolkit project.

    Copyright (c) 2006 - 2025 by Graeme Geldenhuys.

    See the file COPYING.modifiedLGPL, included in this distribution,
    for details about redistributing fpGUI.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

    Description:
      Defines a Memo control. Also known as a multi-line text edit control.
}

unit fpg_memo;

{$I fpg_defines.inc}

interface

uses
  Classes,
  SysUtils,
  fpg_base,
  fpg_main,
  fpg_widget,
  fpg_scrollbar,
  fpg_menu;

type

  TfpgMemo = class(TfpgWidget)
  private
    const Top_Margin = 3;
  private
    FBorderStyle: TfpgEditBorderStyle;
    FLines: TStringList;
    FMaxLength: integer;
    FCursorPos: integer;
    FCursorLine: integer;
    FOnChange: TNotifyEvent;
    FSideMargin: integer;
    FSelStartLine: integer;
    FSelEndLine: integer;
    FSelStartPos: integer;
    FSelEndPos: integer;
    FSelecting: boolean;
    FMouseDragging: boolean;
    FDrag: TfpgDrag;
    FDNDMaybe: Boolean;
    FMouseDragPos: integer;
    FFont: TfpgFontResourceBase;
    FDrawOffset: integer;
    FLineHeight: integer;
    FFirstLine: integer;
    FTabWidth: integer;
    FUseTabs: boolean;
    FVScrollBar: TfpgScrollBar;
    FHScrollBar: TfpgScrollBar;
    FWrapping: boolean;
    FLongestLineWidth: TfpgCoord;
    FPopupMenu: TfpgPopupMenu;
    FDefaultPopupMenu: TfpgPopupMenu;
    FReadOnly: Boolean;
    FUpdateCount: integer;
    FCaretPosition: TfpgPoint;
    function    GetFontDesc: string;
    procedure   SetBorderStyle(const AValue: TfpgEditBorderStyle);
    procedure   SetFontDesc(const AValue: string);
    function    TabbedTextWidth(const AText: TfpgString): integer;
    procedure   RecalcLongestLine;
    procedure   DeleteSelection;
    procedure   DoCopy;
    procedure   DoOnChange;
    procedure   AdjustCursor;
    function    LineCount: integer;
    function    GetLineText(linenum: integer): string;
    procedure   SetLineText(linenum: integer; Value: string);
    function    GetCursorX: integer;
    function    CurPosByX(x: integer; const line: string): integer;
    procedure   SetCPByX(x: integer);
    procedure   SetCaretPosition(ALine, APosition: Integer);
    function    CurrentLine: string;
    procedure   CursorPosFromXY(X,Y: Integer; out ACursorLine: Integer; out ACursorPos: Integer);
    function    VisibleLines: integer;
    function    VisibleWidth: integer;
    procedure   VScrollBarMove(Sender: TObject; position: integer);
    procedure   HScrollBarMove(Sender: TObject; position: integer);
    procedure   SetText(const AValue: TfpgString);
    function    GetText: TfpgString;
    procedure   SetCursorLine(aValue: integer);
    procedure   UpdateScrollBarCoords;
    procedure   DefaultPopupCut(Sender: TObject);
    procedure   DefaultPopupCopy(Sender: TObject);
    procedure   DefaultPopupPaste(Sender: TObject);
    procedure   DefaultPopupClearAll(Sender: TObject);
    procedure   DefaultPopupInsertFromCharmap(Sender: TObject);
    procedure   SetDefaultPopupMenuItemsState;
    procedure   ShowDefaultPopupMenu(const x, y: integer; const shiftstate: TShiftState); virtual;
    procedure   SetReadOnly(const AValue: Boolean);
    procedure   ResetSelectionVariables;
    procedure   SetCursorPos(const AValue: integer);
    function    GetSelectionText: TfpgString;
    procedure   SetSelectionText(const AText: TfpgString);
    procedure   PaintPreview(ASender: TfpgDrag; ACanvas: TfpgCanvas);
    function    WithinSelection(ALine, APos: Integer): Boolean;
    procedure   DropEnter(ADrop: TfpgDrop);
    procedure   DropMove(ADrop: TfpgDrop; AX, AY: Integer);
    procedure   DropLeave(ADrop: TfpgDrop);
    procedure   DropDrop(ADrop: TfpgDrop; AData: Variant);
  protected
    procedure   DoDragStartDetected; override;
    function    GetDefaultDropHandler: TfpgDropHandler; override;
    procedure   HandleKeyChar(var AText: TfpgChar; var shiftstate: TShiftState; var consumed: boolean); override;
    procedure   HandleKeyPress(var keycode: word; var shiftstate: TShiftState; var consumed: boolean); override;
    procedure   HandleLMouseDown(x, y: integer; shiftstate: TShiftState); override;
    procedure   HandleLMouseUp(x, y: integer; shiftstate: TShiftState); override;
    procedure   HandleRMouseUp(x, y: integer; shiftstate: TShiftState); override;
    procedure   HandleMMouseDown(x, y: integer; shiftstate: TShiftState); override;
    procedure   HandleMouseMove(x, y: integer; btnstate: word; shiftstate: TShiftState); override;
    procedure   HandleResize(dwidth, dheight: integer); override;
    procedure   HandleMouseScroll(x, y: integer; shiftstate: TShiftState; delta: smallint); override;
    procedure   HandlePaint; override;
    procedure   HandleShow; override;
    procedure   HandleMouseEnter; override;
    procedure   HandleMouseExit; override;
    procedure   HandleHide; override;
    procedure   RePaint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor  Destroy; override;
    procedure   UpdateScrollBars;
    procedure   CopyToClipboard;
    procedure   CutToClipboard;
    procedure   PasteFromClipboard;
    procedure   Clear;
    procedure   BeginUpdate;
    procedure   EndUpdate;
    property    CursorPos: integer read FCursorPos write SetCursorPos;
    property    CursorLine: integer read FCursorLine write SetCursorLine;
    property    Font: TfpgFontResourceBase read FFont;
    property    LineHeight: integer read FLineHeight;
    property    MaxLength: integer read FMaxLength write FMaxLength;
    property    TabWidth: integer read FTabWidth write FTabWidth;
    property    Text: TfpgString read GetText write SetText;
    property    UseTabs: boolean read FUseTabs write FUseTabs default False;
    property    PopupMenu: TfpgPopupMenu read FPopupMenu write FPopupMenu;
    Property    SelectionText : TfpgString Read GetSelectionText Write SetSelectionText;
  published
    property    Align;
    property    BackgroundColor default clBoxColor;
    property    BorderStyle: TfpgEditBorderStyle read FBorderStyle write SetBorderStyle default ebsDefault;
    property    Enabled;
    property    FontDesc: string read GetFontDesc write SetFontDesc;
    property    Hint;
    property    Lines: TStringList read FLines;
    property    ParentShowHint;
    property    ReadOnly: Boolean read FReadOnly write SetReadOnly default False;
    property    ShowHint;
    property    TabOrder;
    property    TextColor;
    property    OnChange: TNotifyEvent read FOnChange write FOnChange;
    property    OnDragStartDetected;
    property    OnEnter;
    property    OnExit;
    property    OnKeyChar;
    property    OnKeyPress;
    property    OnMouseDown;
    property    OnMouseExit;
    property    OnMouseEnter;
    property    OnMouseMove;
    property    OnMouseUp;
    property    OnPaint;
    property    OnShowHint;
  end;


function CreateMemo(AOwner: TComponent; x, y, w, h: TfpgCoord): TfpgMemo;


implementation

uses
  fpg_stringutils
  ,fpg_constants
  ,fpg_dialogs
  ;

const
  // internal popupmenu item names
  ipmCut        = 'miDefaultCut';
  ipmCopy       = 'miDefaultCopy';
  ipmPaste      = 'miDefaultPaste';
  ipmClearAll   = 'miDefaultClearAll';
  ipmCharmap    = 'miDefaultCharmap';


type
  // custom stringlist that will notify the memo of item changes
  TfpgMemoStrings = class(TStringList)
  protected
    Memo: TfpgMemo;  { this is just a reference }
  public
    constructor Create(AMemo: TfpgMemo); reintroduce;
    function    Add(const s: String): Integer; override;
    procedure   Clear; override;
    procedure   Delete(Index: Integer); override;
    procedure   Insert(Index: Integer; const S: string); override;
  end;

  { TMemoDropHandler }

  TMemoDropHandler = class(TfpgDropHandler)
  protected
    procedure   Enter(ADrop: TfpgDrop); override;
    procedure   Leave(ADrop: TfpgDrop); override;
    procedure   Move(ADrop: TfpgDrop; AX, AY: Integer); override;
    procedure   Drop(ADrop: TfpgDrop; AData: Variant); override;
  end;

var
  lDefaultDropHandler: TMemoDropHandler;


{ TMemoDropHandler }

procedure TMemoDropHandler.Enter(ADrop: TfpgDrop);
begin
  TfpgMemo(ADrop.Widget).DropEnter(ADrop);
end;

procedure TMemoDropHandler.Leave(ADrop: TfpgDrop);
begin
  TfpgMemo(ADrop.Widget).DropLeave(ADrop);
end;

procedure TMemoDropHandler.Move(ADrop: TfpgDrop; AX, AY: Integer);
begin
  TfpgMemo(ADrop.Widget).DropMove(ADrop, AX, AY);
end;

procedure TMemoDropHandler.Drop(ADrop: TfpgDrop; AData: Variant);
begin
  TfpgMemo(ADrop.Widget).DropDrop(ADrop, AData);
end;

{ TfpgMemoStrings }

constructor TfpgMemoStrings.Create(AMemo: TfpgMemo);
begin
  inherited Create;
  Memo := AMemo;
end;

function TfpgMemoStrings.Add(const s: String): Integer;
begin
  Memo.BeginUpdate;
  Result := inherited Add(s);
  Memo.EndUpdate;
end;

procedure TfpgMemoStrings.Delete(Index: Integer);
begin
  Memo.BeginUpdate;
  inherited Delete(Index);
  Memo.EndUpdate;
end;

procedure TfpgMemoStrings.Insert(Index: Integer; const S: string);
begin
  Memo.BeginUpdate;
  inherited Insert(Index, S);
  Memo.EndUpdate;
end;

procedure TfpgMemoStrings.Clear;
begin
  if Assigned(Memo) then
    Memo.BeginUpdate;
  inherited Clear;
  if Assigned(Memo) then
    Memo.EndUpdate;
end;




{ TfpgMemo }


function CreateMemo(AOwner: TComponent; x, y, w, h: TfpgCoord): TfpgMemo;
begin
  Result       := TfpgMemo.Create(AOwner);
  Result.Left  := x;
  Result.Top   := y;
  Result.Width := w;
  if h > 0 then
    Result.Height := h;
end;


procedure TfpgMemo.SetCursorLine(aValue: integer);
var
  i: integer;
  MaxLine: integer;
  yp: integer;
begin
  if (aValue < 0) or (aValue = FCursorLine) or (AValue > FLines.Count-1) then
    Exit; // wrong value

  if aValue < FFirstLine then
  begin
    FFirstLine  := aValue; // moves the selected line to the top of the displayed rectangle
    FCursorLine := aValue;
    FCursorPos  := 0;
    FSelStartPos  := FCursorPos;
    FSelStartLine := FCursorLine;
    FSelEndLine   := -1;
    AdjustCursor;
    RePaint;
    Exit;
  end;
  yp      := 2;
  MaxLine := 0;
  for i := FFirstLine to LineCount-1 do
  begin
    yp := yp + LineHeight;
    if yp > ActualHeight then
    begin
      MaxLine := i - 1;
      break;
    end;
  end;
  if MaxLine < aValue then
  begin
    FFirstLine  := aValue;
    FCursorLine := aValue;
    FCursorPos  := 0;
    FSelStartPos  := FCursorPos;
    FSelStartLine := FCursorLine;
    FSelEndLine   := -1;
    AdjustCursor;
    RePaint;
  end
  else
  begin
    FCursorLine := aValue;
    FCursorPos  := 0;
    FSelStartPos  := FCursorPos;
    FSelStartLine := FCursorLine;
    FSelEndLine   := -1;
    AdjustCursor;
    RePaint;
  end;
end;

procedure TfpgMemo.UpdateScrollBarCoords;
var
  HWidth: integer;
  VHeight: integer;
begin
  VHeight := ActualHeight - 4;
  HWidth  := ActualWidth - 4;

  if FVScrollBar.Visible then
    Dec(HWidth, FVScrollBar.ActualWidth);
  if FHScrollBar.Visible then
    Dec(VHeight, FHScrollBar.ActualHeight);

  FHScrollBar.Top     := ActualHeight - FHScrollBar.ActualHeight - 2;
  FHScrollBar.Left    := 2;
  FHScrollBar.Width   := HWidth;

  FVScrollBar.Top     := 2;
  FVScrollBar.Left    := ActualWidth - FVScrollBar.ActualWidth - 2;
  FVScrollBar.Height  := VHeight;

  FVScrollBar.UpdatePosition;
  FHScrollBar.UpdatePosition;
end;

procedure TfpgMemo.DefaultPopupCut(Sender: TObject);
begin
  if ReadOnly then
    Exit;
  CutToClipboard;
end;

procedure TfpgMemo.DefaultPopupCopy(Sender: TObject);
begin
  if ReadOnly then
    Exit;
  CopyToClipboard;
end;

procedure TfpgMemo.DefaultPopupPaste(Sender: TObject);
begin
  if ReadOnly then
    Exit;
  PasteFromClipboard;
end;

procedure TfpgMemo.DefaultPopupClearAll(Sender: TObject);
begin
  if ReadOnly then
    Exit;
  Clear;
end;

procedure TfpgMemo.DefaultPopupInsertFromCharmap(Sender: TObject);
var
  s: TfpgString;
begin
  if ReadOnly then
    Exit;
  s := fpgShowCharMap;
  if s <> '' then
    SetSelectionText(s);
end;

procedure TfpgMemo.SetDefaultPopupMenuItemsState;
var
  i: integer;
  itm: TfpgMenuItem;
  b: boolean;

  function SomethingSelected: boolean;
  begin
    Result := SelectionText <> '';
  end;

begin
  b := SomethingSelected;
  for i := 0 to FDefaultPopupMenu.ComponentCount-1 do
  begin
    if FDefaultPopupMenu.Components[i] is TfpgMenuItem then
    begin
      itm := TfpgMenuItem(FDefaultPopupMenu.Components[i]);
      // enabled/disable menu items
      if itm.Name = ipmCut then
        itm.Enabled := (not ReadOnly) and b
      else if itm.Name = ipmCopy then
        itm.Enabled := b
      else if itm.Name = ipmPaste then
        itm.Enabled := (not ReadOnly) and (fpgClipboard.Text <> '')
      else if itm.Name = ipmClearAll then
        itm.Enabled := (not ReadOnly) and (Text <> '')
      else if itm.Name = ipmCharmap then
        itm.Enabled := (not ReadOnly);
    end;
  end;
end;

procedure TfpgMemo.ShowDefaultPopupMenu(const x, y: integer;
  const shiftstate: TShiftState);
var
  itm: TfpgMenuItem;
begin
  if not Assigned(FDefaultPopupMenu) then
  begin
    FDefaultPopupMenu := TfpgPopupMenu.Create(nil);
    itm := FDefaultPopupMenu.AddMenuItem(rsCut, '', @DefaultPopupCut);
    itm.Name := ipmCut;
    itm := FDefaultPopupMenu.AddMenuItem(rsCopy, '', @DefaultPopupCopy);
    itm.Name := ipmCopy;
    itm := FDefaultPopupMenu.AddMenuItem(rsPaste, '', @DefaultPopupPaste);
    itm.Name := ipmPaste;
    itm := FDefaultPopupMenu.AddMenuItem(rsDelete, '', @DefaultPopupClearAll);
    itm.Name := ipmClearAll;
    itm := FDefaultPopupMenu.AddMenuItem('-', '', nil);
    itm.Name := 'N1';
    itm := FDefaultPopupMenu.AddMenuItem(rsInsertFromCharacterMap, '', @DefaultPopupInsertFromCharmap);
    itm.Name := ipmCharmap;
  end;

  SetDefaultPopupMenuItemsState;
  FDefaultPopupMenu.ShowAt(self, x, y);
end;

procedure TfpgMemo.SetReadOnly(const AValue: Boolean);
begin
  if FReadOnly = AValue then exit;
  FReadOnly := AValue;
  RePaint;
end;

procedure TfpgMemo.ResetSelectionVariables;
begin
  FSelecting      := False;
  FSelStartPos    := FCursorPos;
  FSelEndPos      := FCursorPos;
  FSelStartLine   := FCursorLine;
  FSelEndLine     := -1; //FCursorLine;
  FMouseDragging  := False;
end;

procedure TfpgMemo.SetCursorPos(const AValue: integer);
var
  x: integer;
begin
  if FCursorPos = AValue then
    exit;

  if AValue = 0 then
    FCursorPos := AValue
  else
  begin
    x := UTF8Length(FLines[CursorLine]);
    if AValue > x then  { can't set Cursorpos greater than number of characters on that line }
      FCursorPos := x
    else
      FCursorPos := AValue;
  end;
  FSelStartPos  := FCursorPos;
  FSelEndPos    := FCursorPos;
  AdjustCursor;
  Repaint;
end;

constructor TfpgMemo.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  Focusable   := True;
  FFont       := fpgApplication.FontManager.GetFont('#Edit1');
  FHeight     := FFont.GetHeight * 3 + 4;
  FWidth      := 120;
  FPreferredSize.SetSize(FWidth, FHeight);
  FLineHeight := FFont.GetHeight + 2;
  FSideMargin := 3;
  FMaxLength  := 0;
  FWrapping   := False;
  FOnChange   := nil;
  FTextColor  := Parent.TextColor;
  FBackgroundColor := clBoxColor;
  FUseTabs    := False;
  FTabWidth   := 8;
  FMinWidth   := 20;
  FMinHeight  := 30;
  FPopupMenu  := nil;
  FDefaultPopupMenu := nil;
  FReadOnly   := False;
  FUpdateCount := 0;
  FBorderStyle := ebsDefault;

  FLines      := TfpgMemoStrings.Create(self);
  FFirstLine  := 0;
  FCursorLine := 0;

  ResetSelectionVariables;

  FDrawOffset    := 0;

  FVScrollBar          := TfpgScrollBar.Create(self);
  FVScrollBar.Orientation := orVertical;
  FVScrollBar.OnScroll := @VScrollBarMove;
  FVScrollBar.Visible  := False;

  FHScrollBar          := TfpgScrollBar.Create(self);
  FHScrollBar.Orientation := orHorizontal;
  FHScrollBar.OnScroll := @HScrollBarMove;
  FHScrollBar.ScrollStep := 5;
  FHScrollBar.Visible  := False;
end;

destructor TfpgMemo.Destroy;
begin
  if Assigned(FDefaultPopupMenu) then
    FDefaultPopupMenu.Free;
  TfpgMemoStrings(FLines).Free;
  FFont := nil;  // Automatic ref count decrement and cleanup
  DropHandler := nil; // This frees the drophandler object
  inherited Destroy;
end;

function TfpgMemo.TabbedTextWidth(const AText: TfpgString): integer;
var
  tstop, p, i: integer;
  s: string;
begin
  result := 0;
  if AText = '' then exit;
  tstop := FFont.GetTextWidth(' ') * FTabWidth; // Use space instead of '+'
  p := 1;
  for i := 1 to length(AText) do
  begin
    if AText[i] = #9 then
    begin
      s := copy(AText, p, i - p);
      if s <> '' then
        inc(result, FFont.GetTextWidth(s));
      if tstop > 0 then
        inc(result, tstop - (result mod tstop));
      p := i + 1;
    end;
  end;
  // handle remaining part of the string
  if p <= length(AText) then
  begin
    s := copy(AText, p, length(AText) - p + 1);
    inc(result, FFont.GetTextWidth(s));
  end;
end;

procedure TfpgMemo.RecalcLongestLine;
var
  n: integer;
  lw: TfpgCoord;
begin
  FLongestLineWidth := 0;
  for n := 0 to LineCount-1 do
  begin
    lw := TabbedTextWidth(getlinetext(n));
    if lw > FlongestLineWidth then
      FlongestLineWidth := lw;
  end;
end;

procedure TfpgMemo.PaintPreview(ASender: TfpgDrag; ACanvas: TfpgCanvas);
var
  DragLines: TStringList;
  i,
  x,
  y: Integer;
begin
  ACanvas.Clear(BackgroundColor);
  DragLines := TStringList.Create;
  DragLines.Text:=FDrag.MimeData.Text;

  x := 0;
  y := 0;

  for i := 0 to DragLines.Count -1 do
  begin
    ACanvas.DrawText(x,y, DragLines.Strings[i]);
    Inc(y, ACanvas.Font.GetHeight());
  end;

  DragLines.Free;
end;

function TfpgMemo.WithinSelection(ALine, APos: Integer): Boolean;
begin
  Result := (FSelEndLine > -1)
    and (((ALine = FSelStartLine) and (APos >= FSelStartPos)) or (ALine > FSelStartLine))
    and (((ALine = FSelEndLine) and (APos <= FSelEndPos)) or (ALine < FSelEndLine))
end;

procedure TfpgMemo.DropEnter(ADrop: TfpgDrop);
{$IFDEF DND_DEBUG}
var
  M : TfpgMimeDataItem;
{$ENDIF}
begin
  {$IFDEF DND_DEBUG}
  for M In ADrop.Mimetypes do
    WriteLN(M.format);
  {$ENDIF}
  // Sets MimeChoice
  ADrop.AcceptMimeType(['UTF8_STRING',MIME_TEXT_PLAIN]);
  {$IFDEF DND_DEBUG}
  WriteLn('Drop Enter. MimeChoice = ', ADrop.MimeChoice);
  {$ENDIF}
end;

procedure TfpgMemo.DropMove(ADrop: TfpgDrop; AX, AY: Integer);
var
  Line: Integer;
  Position: Integer;
begin
  Line := 0;
  Position := 0;
  if (ADrop.SourceWidget = self) and (WithinSelection(Line, Position)) then
    Exit; // =>

  if (ADrop.MimeChoice <> '') and GetClientRect.ContainsPoint(fpgPoint(AX, AY)) then
  begin
    CursorPosFromXY(AX, AY, Line, Position);
    if ADrop.SourceWidget = Self then
    begin
      if WithinSelection(Line, Position) then
      begin
        ADrop.CanDrop:=False;
        Exit;
      end;
      ADrop.DropAction:=daMove;
    end;

    ADrop.CanDrop := True;

    // MoveCursor
    // does not change cursor position or selection, only the caret is changed
    SetCaretPosition(Line,Position);
  end
  else
    ADrop.CanDrop := False;
end;

procedure TfpgMemo.DropLeave(ADrop: TfpgDrop);
begin
  // do nothing..?
end;

procedure TfpgMemo.DropDrop(ADrop: TfpgDrop; AData: Variant);
var
  S : String;
  Line: Integer = 0;
  Position: Integer = 0;
  NewLines: TStringList;
  PartBegin: String = '';
  PartEnd: String = '';
  i: Integer;
begin
  CursorPosFromXY(ADrop.MousePos.X, ADrop.MousePos.Y, Line, Position);
  if (ADrop.SourceWidget = self) and (WithinSelection(Line, Position)) then
    Exit; // =>

  S := AData;

  NewLines := TStringList.Create;
  NewLines.Text:=s;

  if ADrop.SourceWidget = Self then
  begin
    if Line < FSelStartLine then
    begin
      Inc(FSelStartLine, NewLines.Count-1);
      Inc(FSelEndLine, NewLines.Count-1);
    end;
    if (Line = FSelStartLine) and (Position < FSelStartPos) then
    begin
      Inc(FSelStartLine, NewLines.Count-1);
      Inc(FSelEndLine, NewLines.Count-1);
      Inc(FSelStartPos, Length8(NewLines[NewLines.Count-1]))
    end;
  end;


  // split the line we are dropping into
  PartBegin:=Copy8(Lines.Strings[Line], 1, Position);
  PartEnd  :=Copy8(Lines.Strings[Line], Position+1, Length8(Lines.Strings[Line]));

  for i := 0 to NewLines.Count-1 do
  begin
    if i = 0 then
      S := PartBegin + NewLines[0]
    else
      S := NewLines[i];

    if i = NewLines.Count-1 then
      S := S + PartEnd;

    if i = 0 then
      Lines.Delete(Line+i);
    Lines.Insert(Line+i, S);

  end;

  SetCursorLine(Line+i);
  SetCursorPos(Length8(S));

  RePaint;

  NewLines.Free;

end;

procedure TfpgMemo.DoDragStartDetected;
var
  WidestLine: Integer = 0;
  w: integer;
  SelLines: TStringList;
  l: String;
  Action: TfpgDropAction;
begin
  if not FDNDMaybe then
      Exit;

  if Assigned(FOnDragStartDetected) then
    inherited DoDragStartDetected
  else
  begin
    // it's safe to modify FDragStartPos now since it's used to detect for DoDragStartDetected
    // FDragStartPos is used to set the position of the preview window from the mouse cursor
    FDragStartPos := fpgPoint(-10,0);
    FDrag := TfpgDrag.Create(Self);
    FDrag.MimeData := TfpgMimeData.Create;
    FDrag.MimeData.Text:=SelectionText;
    FDrag.OnPaintPreview:=@PaintPreview;

    // find out how wide the preview should be
    SelLines := TStringList.Create;
    SelLines.Text:=FDrag.MimeData.Text;
    for l in SelLines do
    begin
      w := TabbedTextWidth(l);
      if w > WidestLine then
        WidestLine := w;
    end;

    SelLines.Free;

    FDrag.PreviewSize := fpgSize(WidestLine, Canvas.Font.GetHeight() * (FSelEndLine - FSelStartLine + 1));
    Action := FDrag.Execute([daCopy, daMove]);
    case Action of
      daCopy: ;
      daMove: DeleteSelection;
    end;
  end;
end;

function TfpgMemo.GetDefaultDropHandler: TfpgDropHandler;
begin
  if lDefaultDropHandler = nil then
    lDefaultDropHandler := TMemoDropHandler.Create;

  Result := lDefaultDropHandler;
end;

function TfpgMemo.GetFontDesc: string;
begin
  if Assigned(FFont) then
    Result := FFont.FontDesc
  else
    Result := '';
end;

procedure TfpgMemo.SetBorderStyle(const AValue: TfpgEditBorderStyle);
begin
  if FBorderStyle = AValue then
    exit;
  FBorderStyle := AValue;
  RePaint;
end;

procedure TfpgMemo.DeleteSelection;
var
  n: integer;
  selsl: integer;
  selsp: integer;
  selel: integer;
  selep: integer;
  ls: string;
  len: integer;
  st: integer;
begin
  if ReadOnly then
    Exit;
  if (FSelEndLine < 0) or (FSelStartLine<0) then
    Exit;

  if (FSelStartLine shl 16) + FSelStartPos <= (FSelEndLine shl 16) + FSelEndPos then
  begin
    selsl := FSelStartLine;
    selsp := FSelStartPos;
    selel := FSelEndLine;
    selep := FSelEndPos;
  end
  else
  begin
    selel := FSelStartLine;
    selep := FSelStartPos;
    selsl := FSelEndLine;
    selsp := FSelEndPos;
  end;

  for n := selsl to selel do
  begin
    ls := GetLineText(n);

    if selsl < n then
      st  := 0
    else
      st  := selsp;
    if selel > n then
      len := UTF8Length(ls)
    else
      len := selep - st;

    UTF8Delete(ls, st + 1, len);
    SetLineText(n, ls);
  end;

  if selsl < selel then
  begin
    ls := GetlineText(selsl);
    ls := ls + GetLineText(selel);
    SetLineText(selsl, ls);
  end;

  //delete moves lines up, so delete same line number over and over.
  for n := (selsl+1) to selel do
    FLines.Delete(selsl+1);

  FCursorPos  := selsp;
  FCursorLine := selsl;
  FSelStartPos := FCursorPos;
  FSelEndPos := FCursorPos;
  FSelStartLine := selsl;
  FSelEndLine := -1;
end;

procedure TfpgMemo.DoCopy;
begin
  if FSelEndLine < 0 then
    Exit;

  fpgClipboard.Text := SelectionText;
end;

procedure TfpgMemo.DoOnChange;
begin
  if Assigned(FOnChange) then
    FOnChange(self);
end;

procedure TfpgMemo.SetSelectionText(const AText: TfpgString);
var
  s: TfpgString;
  si: TfpgString;       { beginning of line to cursor }
  si8: TfpgString;
  lineend: TfpgString;  { from cursor to end of line }
  n: integer;
  l: integer;
  lcnt: integer;
begin
  if ReadOnly then
    Exit;
  DeleteSelection;
  s := AText;

  si := UTF8Copy(CurrentLine,1,FCursorPos);
  lineend := UTF8Copy(CurrentLine,FCursorPos+1, UTF8Length(CurrentLine));
  if FCursorLine = -1 then  { first time in, FLines has no data yet }
    l := 0
  else
    l := FCursorLine;

  n := 1;
  lcnt := 0;
  si8 := '';
  while n <= length(s) do
  begin
    if (s[n] = #13) or (s[n] = #10) then
    begin
      if lcnt = 0 then
        SetLineText(l, si + si8)
      else
        FLines.Insert(l, si + si8);

      si := '';
      si8 := '';
      inc(lcnt);
      inc(l);

      // skip multibyte line end:
      if (s[n]=#13) and (n < length(s)) and (s[n+1]=#10) then inc(n);
    end
    else
    begin
      si8 := si8 + s[n];
    end;
    inc(n);
  end;

  si := si + si8;

  FCursorPos := UTF8Length(si);
  si := si + lineend;

  if lcnt = 0 then
  begin
    SetLineText(l, si)
  end
  else
  begin
    FLines.Insert(l, si);
    FCursorLine := l;
  end;

  AdjustCursor;
  ResetSelectionVariables;
  Repaint;
end;

procedure TfpgMemo.AdjustCursor;
var
  tw: integer;
begin
  // horizontal adjust
  RecalcLongestLine;
  tw := GetCursorX - FSideMargin;

  if tw > VisibleWidth - 2 then
    inc(FDrawOffset, tw - VisibleWidth + 2)
  else if tw < 0 then
  begin
    inc(FDrawOffset, tw);
    if FDrawOffset > 2 then
      Dec(FDrawOffset, 2)
    else
      FDrawOffset:=0;
  end;

  // vertical adjust
  if FCursorLine < FFirstLine then
    FFirstLine := FCursorLine;
  if FCursorline - FFirstLine + 1 > VisibleLines then
    FFirstLine := FCursorline - VisibleLines + 1;

  if (FFirstLine + VisibleLines) > LineCount then
  begin
    FFirstLine := LineCount - VisibleLines + 1;
    if FFirstline < 0 then
      FFirstLine := 0;
  end;

  UpdateScrollbars;
end;

procedure TfpgMemo.UpdateScrollBars;
var
  vlines: integer;
  vsbw: integer;
  hsbwas: boolean;
  vsbwas: boolean;
  vsbvis: boolean;
begin
  hsbwas := FHScrollBar.Visible;
  vsbwas := FVScrollBar.Visible;
  vlines := (ActualHeight - (FSideMargin shl 1)) div Lineheight;
  vsbvis := (LineCount > vlines);

  if vsbvis then
    vsbw := FVScrollBar.ActualWidth
  else
    vsbw := 0;

  FHScrollBar.Visible := FLongestLineWidth > (ActualWidth - vsbw - FSideMargin * 2) - 1;

  if FHScrollBar.Visible and not vsbvis then
  begin
    // recheck vertical scrollbar
    vlines := (ActualHeight - (FSideMargin shl 1) - FHScrollBar.ActualHeight) div Lineheight;
    vsbvis := (LineCount > vlines);
  end;

  FVScrollBar.Visible := vsbvis;

  UpdateScrollBarCoords;

  if FHScrollBar.Visible then
  begin
    FHScrollBar.Min := 0;
    FHScrollBar.Max := FLongestLineWidth - VisibleWidth - 1;
    if (FLongestLineWidth <= 0) or (FLongestLineWidth <= VisibleWidth) then
      FHScrollBar.SliderSize := 1
    else
      FHScrollBar.SliderSize := VisibleWidth / FLongestLineWidth;
    FHScrollBar.Position := FDrawOffset;
    FHScrollBar.RepaintSlider;
  end;

  if FVScrollBar.Visible then
  begin
    FVScrollBar.Min        := 0;
    // TODO: Look at calculation of vlines value to improve this!
    if LineCount > 0 then
    begin
      FVScrollBar.SliderSize := VisibleLines / LineCount;
      FVScrollBar.Max        := LineCount - VisibleLines;
    end
    else
    begin
      FVScrollBar.SliderSize := 0.5;
      FVScrollBar.Max        := 10;
    end;
    FVScrollBar.Position   := FFirstLine;
    FVScrollBar.RepaintSlider;
  end;

  if (hsbwas <> FHScrollBar.Visible) or (vsbwas <> FVScrollBar.Visible) then
    AdjustCursor;
end;

function TfpgMemo.LineCount: integer;
begin
  Result := FLines.Count;
end;

function TfpgMemo.GetLineText(linenum: integer): string;
begin
  if LineCount = 0 then
    FLines.Add('');
  if (linenum >= 0) and (linenum < LineCount) then
    Result := FLines.Strings[linenum]
  else
    Result := '';
end;

procedure TfpgMemo.SetFontDesc(const AValue: string);
begin
  FFont := nil;  // Release old font (automatic ref count decrement)
  FFont := fpgApplication.FontManager.GetFont(AValue);
  FLineHeight := FFont.GetHeight + 2;
  RecalcLongestLine;
  UpdateScrollBars;
  RePaint;
end;

procedure TfpgMemo.SetLineText(linenum: integer; Value: string);
begin
  FLines.Strings[linenum] := Value;
end;

function TfpgMemo.GetCursorX: integer;
begin
  Result := TabbedTextWidth(UTF8copy(CurrentLine, 1, FCursorPos))
    - FDrawOffset + FSideMargin;
end;

function TfpgMemo.CurPosByX(x: integer; const line: string): integer;
var
  tstop, cpx, adj, cw: integer;
  ls, c: string;
begin
  // searching the appropriate character position
  cpx := 0;
  adj := -FDrawOffset + FSideMargin;
  tstop := TabbedTextWidth(#9); // tabstop width
  for result := 0 to UTF8Length(line)-1 do
  begin
    c:=UTF8Copy(line, result+1, 1);
    if c=#9 then
      cw:=tstop - (cpx mod tstop)
    else
      cw := FFont.GetTextWidth(c);
    // "shr 1" is fastest "div 2"
    if x <= adj + (cw shr 1) then exit;
    inc(cpx, cw);
    inc(adj, cw);
  end;
  // not found. so x > the middle of the last char
  inc(result);
end;

// Set cursor position by X
procedure TfpgMemo.SetCPByX(x: integer);
begin
  FCursorPos := CurPosByX(x, CurrentLine);
end;

procedure TfpgMemo.SetCaretPosition(ALine, APosition: Integer);
var
  tw: Integer;
  yp: Integer;
begin
  tw := TabbedTextWidth(UTF8Copy(GetLineText(ALine), 1, APosition));
  yp := Top_Margin + (LineHeight * (ALine - FFirstLine));

  if (APosition <> FCaretPosition.X) or (ALine <> FCaretPosition.Y) then
  begin
    if fpgCaret.IsVisible(Canvas) and ((ALine <> FCursorLine) or (APosition <> FCursorPos)) then
      fpgCaret.InvertCaret;

    fpgCaret.SetCaret(Canvas, -FDrawOffset + FSideMargin + tw, yp, fpgCaret.Width, FFont.GetHeight);
  end;

  if FCaretPosition = fpgPoint(ALine, APosition) then
    fpgCaret.ResetTimeout;

  FCaretPosition := fpgPoint(ALine, APosition);
end;

function TfpgMemo.CurrentLine: string;
begin
  Result := GetLineText(FCursorLine);
end;

procedure TfpgMemo.CursorPosFromXY(X, Y: Integer; out ACursorLine: Integer; out ACursorPos: Integer);
var
  lnum: integer;
begin
  // searching the appropriate character position
  lnum := FFirstLine + (y - FSideMargin) div LineHeight;
  if lnum > (LineCount-1) then
    lnum := LineCount-1;
  if lnum < 0 then  // above the first line, or no lines yet
    lnum := 0;
  ACursorLine := lnum;
  ACursorPos  := CurPosByX(X, GetLineText(lnum));
end;

function TfpgMemo.VisibleLines: integer;
var
  sh: integer;
begin
  if FHScrollBar.Visible then
    sh := 18
  else
    sh := 0;
  Result := (ActualHeight - (FSideMargin shl 1) - sh) div Lineheight;
end;

function TfpgMemo.VisibleWidth: integer;
var
  sw: integer;
begin
  if FVScrollBar.Visible then
    sw := FVScrollBar.ActualWidth
  else
    sw := 0;
  Result := (ActualWidth - (FSideMargin shl 1) - sw);
end;

procedure TfpgMemo.HandleShow;
begin
  inherited HandleShow;
  if (csLoading in ComponentState) then
    Exit;
  RecalcLongestLine;
  UpdateScrollBars;
  UpdateScrollBarCoords;
end;

procedure TfpgMemo.HandleMouseEnter;
begin
  inherited HandleMouseEnter;
  MouseCursor := mcIBeam;
end;

procedure TfpgMemo.HandleMouseExit;
begin
  inherited HandleMouseExit;
  MouseCursor := mcDefault;
end;

procedure TfpgMemo.HandleHide;
begin
  fpgCaret.UnSetCaret(Canvas);
  inherited;
end;

procedure TfpgMemo.RePaint;
begin
  if FUpdateCount <= 0 then
    inherited RePaint;
end;

procedure TfpgMemo.VScrollBarMove(Sender: TObject; position: integer);
begin
  if FFirstLine <> position then
  begin
    FFirstLine := position;
    Repaint;
  end;
end;

procedure TfpgMemo.HScrollBarMove(Sender: TObject; position: integer);
begin
  if position <> FDrawOffset then
  begin
    FDrawOffset := position;
    Repaint;
  end;
end;

procedure TfpgMemo.HandlePaint;

  procedure DrawLineText(ALine: string; AX, AY: integer; var ATabStop: integer);
  var
    c: integer;
    seg: string;
    xp: integer;
  begin
    xp := AX;
    seg := '';
    for c := 1 to Length(ALine) do
    begin
      if ALine[c] = #9 then
      begin
        if seg <> '' then
        begin
          Canvas.DrawString(-FDrawOffset + FSideMargin + xp, AY, seg);
          inc(xp, Canvas.Font.GetTextWidth(seg));
          seg := '';
        end;
        if ATabStop = -1 then
          ATabStop := TabbedTextWidth(#9);
        inc(xp, ATabStop - (xp mod ATabStop));
      end
      else
        seg := seg + ALine[c];
    end;
    if seg <> '' then
      Canvas.DrawString(-FDrawOffset + FSideMargin + xp, AY, seg);
  end;

var
  n: integer;
  selStartX, selEndX, selStart, selLen: integer;
  yp: integer;
  ls: string;
  r: TfpgRect;
  selFirstLine, selFirstPos, selLastLine, selLastPos: integer;
  hasSelection: boolean;
  lineSelected: boolean;
  selColor, selTextColor: TfpgColor;
  selRect: TfpgRect;
  savedClip: TfpgRect;
  tstop: integer;
begin
  inherited HandlePaint;

  { --- draw border --- }
  r.SetRect(0, 0, ActualWidth, ActualHeight);
  case BorderStyle of
    ebsNone:
        begin
          // do nothing
        end;
    ebsDefault:
        begin
          fpgStyle.DrawControlFrame(Canvas, r);
          r.InflateRect(-2, -2);
        end;
    ebsSingle:
        begin
          Canvas.SetColor(clShadow2);
          Canvas.DrawRectangle(r);
          r.InflateRect(-1, -1);
        end;
  end;
  Canvas.SetClipRect(r);

  { --- fill background --- }
  if Enabled and not ReadOnly then
    Canvas.SetColor(FBackgroundColor)
  else
    Canvas.SetColor(clWindowBackground);
  Canvas.FillRectangle(r);

  Canvas.SetFont(FFont);

  { --- design-time placeholder --- }
  if (LineCount = 0) and (csDesigning in ComponentState) then
  begin
    Canvas.TextColor := clShadow1;
    Canvas.DrawText(5, 5, Name + ': ' + ClassName);
  end;

  { --- normalise selection range so First <= Last --- }
  if (FSelStartLine shl 16) + FSelStartPos <= (FSelEndLine shl 16) + FSelEndPos then
  begin
    selFirstLine := FSelStartLine;
    selFirstPos  := FSelStartPos;
    selLastLine  := FSelEndLine;
    selLastPos   := FSelEndPos;
  end
  else
  begin
    selFirstLine := FSelEndLine;
    selFirstPos  := FSelEndPos;
    selLastLine  := FSelStartLine;
    selLastPos   := FSelStartPos;
  end;
  hasSelection := FSelEndLine > -1;

  { --- choose selection colours based on focus state --- }
  if Focused then
  begin
    selColor     := clSelection;
    selTextColor := clSelectionText;
  end
  else
  begin
    selColor     := clInactiveSel;
    selTextColor := clInactiveSelText;
  end;

  { --- paint visible lines --- }
  yp := Top_Margin;
  tstop := -1;
  for n := FFirstLine to LineCount - 1 do
  begin
    ls := GetLineText(n);

    { draw the line text in normal colours }
    Canvas.SetTextColor(FTextColor);
    DrawLineText(ls, 0, yp, tstop);

    { draw selection highlight over this line if applicable }
    lineSelected := hasSelection and (selFirstLine <= n) and (selLastLine >= n);
    if lineSelected then
    begin
      if selFirstLine < n then
        selStart := 0
      else
        selStart := selFirstPos;
      if selLastLine > n then
        selLen := UTF8Length(ls) - selStart
      else
        selLen := selLastPos - selStart;

      selStartX := TabbedTextWidth(UTF8Copy(ls, 1, selStart));
      selEndX   := TabbedTextWidth(UTF8Copy(ls, 1, selStart + selLen));

      { fill selection background }
      selRect.SetRect(
        -FDrawOffset + FSideMargin + selStartX,
        yp,
        selEndX - selStartX,
        LineHeight);
      Canvas.SetColor(selColor);
      Canvas.FillRectangle(selRect);

      { redraw the selected portion of text in selection colours }
      savedClip := Canvas.GetClipRect;
      Canvas.SetClipRect(selRect);
      Canvas.SetTextColor(selTextColor);
      DrawLineText(ls, 0, yp, tstop);
      Canvas.SetClipRect(savedClip);
    end;

    { draw cursor on current line }
    if Focused and (FCursorLine = n) then
      SetCaretPosition(FCursorLine, FCursorPos);

    yp := yp + LineHeight;
    if yp > ActualHeight then
      Break;
  end;

  { handle empty document with focus }
  if (LineCount = 0) and Focused then
    SetCaretPosition(0, 0);

  if not Focused then
    fpgCaret.UnSetCaret(Canvas);

  { the little square in the bottom right corner }
  if FHScrollBar.Visible and FVScrollBar.Visible then
  begin
    Canvas.SetColor(clButtonFace);
    Canvas.FillRectangle(FHScrollBar.Left + FHScrollBar.ActualWidth,
                         FVScrollBar.Top + FVScrollBar.ActualHeight,
                         FVScrollBar.ActualWidth,
                         FHScrollBar.ActualHeight);
  end;
end;

procedure TfpgMemo.HandleKeyChar(var AText: TfpgChar; var shiftstate: TShiftState; var consumed: boolean);
var
  prevval: string;
  s: string;
  ls: string;
begin
  inherited HandleKeyChar(AText, shiftstate, consumed);
  if consumed then
    Exit; //==>

  prevval  := Text;
  s        := AText;

  if (not ReadOnly) then
  begin
    // Printable characters only
    // Note: This is now UTF-8 compliant!
    if (Ord(AText[1]) > 31) and (Ord(AText[1]) < 127) or (Length(AText) > 1) then
    begin
      if (FMaxLength <= 0) or (UTF8Length(FLines.Text) < FMaxLength) then
      begin
        if FCursorLine < 0 then
          FCursorLine := 0;
        DeleteSelection;
        ls := GetLineText(FCursorLine);
        UTF8Insert(s, ls, FCursorPos + 1);
        SetLineText(FCursorLine, ls);
        Inc(FCursorPos);
        FSelStartPos  := FCursorPos;
        FSelStartLine := FCursorLine;
        FSelEndLine   := -1;
        AdjustCursor;
      end;
      consumed := True;
    end;

    if prevval <> Text then
      DoOnChange;
  end; { if not ReadOnly }

  if consumed then
    RePaint;
end;

procedure TfpgMemo.HandleKeyPress(var keycode: word; var shiftstate: TShiftState; var consumed: boolean);
var
  cx, l: integer;
  ls: string;
  ls2: string;
  hasChanged: boolean;
begin
  fpgApplication.HideHint;
  Consumed := True;
  hasChanged := False;
  case CheckClipBoardKey(keycode, shiftstate) of
    ckCopy:
        begin
          DoCopy;
        end;
    ckPaste:
        begin
          SetSelectionText(fpgClipboard.Text);
          if not ReadOnly then
            hasChanged := True;
        end;
    ckCut:
        begin
          DoCopy;
          DeleteSelection;
          if not ReadOnly then
          begin
            AdjustCursor;
            hasChanged := True;
          end;
        end;
  else
    Consumed := False;
  end;

  if not Consumed then
  begin
    // checking for movement keys:
    consumed   := True;
    FSelecting := (ssShift in shiftstate);

    case keycode of
      keyLeft:
        if FCursorPos > 0 then
        begin
          Dec(FCursorPos);
          if (ssCtrl in shiftstate) then begin
            // word search...
            ls:=CurrentLine;
            while (FCursorPos > 0) and (ls[FCursorPos] in not_word)
              do Dec(FCursorPos);
            if FCursorPos=0 then begin
              if FCursorLine>0 then begin
                dec(FCursorLine);
                FCursorPos:=UTF8Length(CurrentLine);
              end;
            end else
              while (FCursorPos > 0) and not (ls[FCursorPos] in not_word)
                do Dec(FCursorPos);
          end;// ...word search
        end
        else if FCursorLine > 0 then
        begin
          Dec(FCursorline);
          FCursorPos:=UTF8Length(CurrentLine);
        end;// left

      keyRight:
        if FCursorPos < UTF8Length(CurrentLine) then
        begin
          Inc(FCursorPos);
          if (ssCtrl in shiftstate) then begin
            // word search...
            ls:=CurrentLine;
            l:=length(ls);
            while (FCursorPos < l) and (ls[FCursorPos] in not_word)
              do Inc(FCursorPos);
            while (FCursorPos < l) and not (ls[FCursorPos] in not_word)
              do Inc(FCursorPos);
            if (FCursorPos=UTF8Length(ls)) and (FCursorLine<LineCount-1) then begin
              Inc(FCursorLine);
              FCursorPos:=0;
            end;
          end;// ...word search
        end
        else if FCursorLine < (LineCount-1) then
        begin
          FCursorPos:=0;
          inc(FCursorLine);
        end;// right

      keyUp:
      begin  // up
        cx := GetCursorX;
        if FCursorLine > 0 then
        begin
          Dec(FCursorline);
          SetCPByX(cx);
        end;
      end;

      keyDown:
      begin
        cx := GetCursorX;
        if FCursorLine < (LineCount-1) then
        begin
          Inc(FCursorline);
          SetCPByX(cx);
        end;
      end;

      keyHome:
      begin
        if (ssCtrl in shiftstate) then
          FCursorLine := 0;
        FCursorPos := 0;
      end;

      keyEnd:
      begin
        if (ssCtrl in shiftstate) then
          FCursorLine := LineCount-1;
        FCursorPos := UTF8Length(CurrentLine);
      end;

      keyPageUp:
        if FCursorLine > 0 then
        begin
          cx := GetCursorX;
          Dec(FCursorLine, VisibleLines);
          if FCursorLine < 0 then
            FCursorLine := 0;
          SetCPByX(cx);
        end;

      keyPageDown:
      begin
        cx := GetCursorX;
        if FCursorLine < (LineCount-1) then
        begin
          Inc(FCursorline, VisibleLines);
          if FCursorLine > (LineCount-1) then
            FCursorLine := LineCount-1;
          SetCPByX(cx);
        end;
      end;

      ord('A'):
      begin
        if [ssShift, ssAlt, ssCtrl]*shiftstate = [ssCtrl] then begin
          if LineCount>0 then begin
            FSelStartLine:=0;
            FSelStartPos:=0;
            FSelEndLine:=LineCount-1;
            FSelEndPos:=UTF8Length(GetLineText(FSelEndLine));
            FCursorLine:=FSelEndLine;
            FCursorPos:=FSelEndPos;
            FSelecting:=true;
          end;
        end else
          consumed:=false;
      end;

      else
        Consumed := False;
    end;

    if Consumed then
    begin
      AdjustCursor;

      if FSelecting then
      begin
        FSelEndPos  := FCursorPos;
        FSelEndLine := FCursorLine;
      end
      else
        ResetSelectionVariables;
    end;
  end;

  if (not Consumed) and (not ReadOnly) then
  begin
    consumed := True;

    case keycode of
      keyReturn,
      keyPEnter:
          begin
            ls  := UTF8Copy(FLines[FCursorline], 1, FCursorPos);
            ls2 := UTF8Copy(FLines[FCursorline], FCursorPos + 1, UTF8Length(FLines[FCursorline]));
            FLines.Insert(FCursorLine, ls);
            Inc(FCursorLine);
            SetLineText(FCursorLine, ls2);
            FCursorPos := 0;
            hasChanged := True;
          end;

      keyBackSpace:
          begin
            if SelectionText <> '' then
              DeleteSelection
            else if FCursorPos > 0 then
            begin
              ls := GetLineText(FCursorLine);
              UTF8Delete(ls, FCursorPos, 1);
              SetLineText(FCursorLine, ls);
              Dec(FCursorPos);
            end
            else if FCursorLine > 0 then
            begin
              ls := CurrentLine;
              FLines.Delete(FCursorLine);
              Dec(FCursorLine);
              FCursorPos := UTF8Length(FLines.Strings[FCursorLine]);
              FLines.Strings[FCursorLine] := FLines.Strings[FCursorLine] + ls;
            end;
            hasChanged := True;
          end;

      keyDelete:
          begin
            ls := GetLineText(FCursorLine);
            if SelectionText <> '' then
              DeleteSelection
            else if FCursorPos < UTF8Length(ls) then
            begin
              UTF8Delete(ls, FCursorPos + 1, 1);
              SetLineText(FCursorLine, ls);
            end
            else if FCursorLine < (LineCount-1) then
            begin
              ls2 := FLines.Strings[FCursorLine+1];
              FLines.Delete(FCursorLine);
              FLines.Strings[FCursorLine] := ls + ls2;
            end;
            hasChanged := True;
          end;

      keyTab:
          begin
            if FUseTabs then
            begin
              if SelectionText<>'' then
                DeleteSelection;
              ls := GetLineText(FCursorLine);
              inc(FCursorPos);
              UTF8Insert(#9, ls, FCursorPos);
              SetLineText(FCursorLine, ls);
              hasChanged := True;
            end
            else
              Consumed := False;
          end;
      else
        Consumed := False;
    end;

    if Consumed then
    begin
      AdjustCursor;
      ResetSelectionVariables;
    end;
  end;

  inherited HandleKeyPress(keycode, shiftstate, consumed);

  if hasChanged then
    DoOnChange;

  if Consumed then
    RePaint;
end;

procedure TfpgMemo.HandleLMouseDown(x, y: integer; shiftstate: TShiftState);
var
  cp: integer = 0;
  lnum: integer = 0;
begin
  CursorPosFromXY(x,y, lnum, cp);

  inherited HandleLMouseDown(x, y, shiftstate);

  // try to detect if we have pressed inside the existing selection area
  if WithinSelection(lnum, cp) then
  begin
    // the mouse is down inside the already selected text
    FMouseDragging := False; // used to select text, so it's false since we are maybe dragging text.
    FDNDMaybe := True; // we might drag the selection...

    // dodragestartdetected will be called when/if the mouse moves
  end
  else
  begin

    // mouse is down outside already selected text.
    ResetSelectionVariables;

    FMouseDragging := True;
    FMouseDragPos  := cp;
    FCursorPos     := cp;
    FCursorLine    := lnum;
    FDNDMaybe      := False;

    if (ssShift in shiftstate) then
    begin
      FSelEndLine := lnum;
      FSelEndpos  := cp;
      FSelecting := True;
    end
    else
    begin
      FSelecting := False;
      FSelStartLine := lnum;
      FSelStartPos  := cp;
      FSelEndLine   := -1;
    end;
    Repaint;
  end;
end;

procedure TfpgMemo.HandleLMouseUp(x, y: integer; shiftstate: TShiftState);
var
  cp: Integer = 0;
  lnum: Integer = 0;
  tmp: Integer;
begin
  inherited HandleLMouseUp(x, y, shiftstate);

  if (FSelEndLine > -1) then
  begin
    if (FSelStartLine > FSelEndLine) then
    begin
      tmp := FSelEndLine;
      FSelEndLine:=FSelStartLine;
      FSelStartLine:=tmp;
      tmp := FSelStartPos;
      FSelStartPos:=FSelEndPos;
      FSelEndPos:=tmp;
    end;
    if (FSelStartLine = FSelEndLine) and (FSelEndPos < FSelStartPos) then
    begin
      tmp := FSelStartPos;
      FSelStartPos:=FSelEndPos;
      FSelEndPos:=tmp;
    end;
    { Its traditional to set the global selection in X11 }
    fpgApplication.selection.Text := GetSelectionText;
  end;

  if FDNDMaybe and not Assigned(FDrag) then
  begin
    CursorPosFromXY(x,y, lnum, cp);
    ResetSelectionVariables;
    FCursorPos     := cp;
    FCursorLine    := lnum;
    RePaint;
  end;


  // FDrag gets freed by the application
  FDrag := nil;
  FDNDMaybe:=False;
end;

procedure TfpgMemo.HandleRMouseUp(x, y: integer; shiftstate: TShiftState);
begin
  inherited HandleRMouseUp(x, y, shiftstate);
  if Assigned(PopupMenu) then
    PopupMenu.ShowAt(self, x, y)
  else
    ShowDefaultPopupMenu(x, y, ShiftState);
end;

procedure TfpgMemo.HandleMMouseDown(x, y: integer; shiftstate: TShiftState);
var
  cp: integer = 0;
  lnum: integer = 0;
begin
  inherited HandleMMouseDown(x, y, shiftstate);
  CursorPosFromXY(x,y, lnum, cp);
  ResetSelectionVariables;
  FCursorPos     := cp;
  FCursorLine    := lnum;
  FSelStartLine  := lnum;
  FSelStartPos   := cp;
  FSelEndLine    := -1;
  SetSelectionText(fpgApplication.selection.Text);
end;

procedure TfpgMemo.HandleMouseMove(x, y: integer; btnstate: word; shiftstate: TShiftState);
var
  lnum: integer;
  cp: integer;
begin
  if not FMouseDragging or ((btnstate and 1) = 0) then
  begin
    FMouseDragging := False;
    Exit;
  end;

  // searching the appropriate character position
  CursorPosFromXY(x,y, lnum, cp);
  if (cp <> FCursorPos) or (lnum <> FCursorLine) then
  begin
    FCursorLine := lnum;
    FSelEndLine := lnum;
    FSelEndPos  := cp;
    FCursorPos  := cp;
    FSelecting := True;

    Repaint;
  end;


  // searching the appropriate character position
  {
  cpx := FFont.TextWidth16(copy16(FText,1,FCursorPos)) + FDrawOffset + FSideMargin;
  cp := FCursorPos;

  s := '';

  for n := 0 to Length16(Text) do
  begin
    cx := FFont.TextWidth16(copy16(Text,1,n)) + FDrawOffset + FSideMargin;
    if abs(cx - x) < abs(cpx - x) then
    begin
      cpx := cx;
      cp := n;
    end;
  end;

  //FMouseDragPos := cp;
  FSelOffset := cp-FSelStart;
  if FCursorPos <> cp then
  begin
    FCursorPos := cp;
    Repaint;
  end;
}
end;

(*
procedure TfpgMemo.HandleWindowScroll(direction, amount: integer);
var
  pfl, pdo : integer;
begin
  inherited HandleWindowScroll(direction, amount);

  pfl := FFirstLine;
  pdo := FDrawOffset;

  if direction = 0 then
  begin
    dec(FFirstLine, amount);
  end;
  if direction = 1 then
  begin
    inc(FFirstLine, amount);
  end;
  if FFirstLine > LineCount - VisibleLines + 1 then FFirstLine := LineCount - VisibleLines + 1;
  if FFirstLine < 1 then FFirstLine := 1;

  if FHScrollBar.Visible then
  begin
    if Direction = 2 then
    begin
      dec(FDrawOffset, amount*16);
    end;
    if Direction = 3 then
    begin
      inc(FDrawOffset, amount*16);
    end;

    if FDrawOffset > FHScrollBar.Max then FDrawOffset := FHScrollBar.Max;
    if FDrawOffset < 0 then FDrawOffset := 0;
  end;

  if (pfl <> FFirstLine) or (pdo <> FDrawOffset) then
  begin
    UpdateScrollBars;
    Repaint;
  end;

end;
*)

procedure TfpgMemo.HandleResize(dwidth, dheight: integer);
begin
  inherited HandleResize(dwidth, dheight);
  if (csLoading in ComponentState) then
    Exit;
  UpdateScrollBarCoords;
  UpdateScrollBars;
end;

procedure TfpgMemo.HandleMouseScroll(x, y: integer; shiftstate: TShiftState;
  delta: smallint);
var
  pfl, pdo : integer;
begin
  inherited HandleMouseScroll(x, y, shiftstate, delta);

  pfl := FFirstLine;
  pdo := FDrawOffset;

  if delta < 0 then
    dec(FFirstLine, abs(delta))   // scroll up
  else
    inc(FFirstLine, abs(delta));  // scroll down

  if FFirstLine > LineCount - VisibleLines{ + 1} then
    FFirstLine := LineCount - VisibleLines {+ 1};
  if FFirstLine < 0 then
    FFirstLine := 0;

  if FHScrollBar.Visible then
  begin
    if FDrawOffset > FHScrollBar.Max then
      FDrawOffset := FHScrollBar.Max;
    if FDrawOffset < 0 then
      FDrawOffset := 0;
  end;

  if (pfl <> FFirstLine) or (pdo <> FDrawOffset) then
  begin
    UpdateScrollBars;
    Repaint;
  end;
end;

function TfpgMemo.GetSelectionText: TfpgString;
var
  n: integer;
  selsl: integer;
  selsp: integer;
  selel: integer;
  selep: integer;
  ls: string;
  len: integer;
  st: integer;
  s: TfpgString;
begin
  if FSelEndLine = -1 then { no text is selected }
  begin
    Result := '';
    Exit;
  end;

  if (FSelStartLine shl 16) + FSelStartPos <= (FSelEndLine shl 16) + FSelEndPos then
  begin
    selsl := FSelStartLine;
    selsp := FSelStartPos;
    selel := FSelEndLine;
    selep := FSelEndPos;
  end
  else
  begin
    selel := FSelStartLine;
    selep := FSelStartPos;
    selsl := FSelEndLine;
    selsp := FSelEndPos;
  end;

  s := '';
  for n := selsl to selel do
  begin
    if n > selsl then
      s := s + LineEnding;

    ls := GetLineText(n);

    if selsl < n then
      st := 0
    else
      st := selsp;

    if selel > n then
      len := UTF8Length(ls)
    else
      len := selep - st;

    s := s + UTF8Copy(ls, st + 1, len);
  end;

  Result := s;
end;

procedure TfpgMemo.CopyToClipboard;
begin
  DoCopy;
end;

procedure TfpgMemo.CutToClipboard;
begin
  DoCopy;
  DeleteSelection;
  AdjustCursor;
  ResetSelectionVariables;
  RePaint;
end;

procedure TfpgMemo.PasteFromClipboard;
begin
  SetSelectionText(fpgClipboard.Text);
end;

procedure TfpgMemo.Clear;
begin
  FLines.Clear;
  { not sure if all of these are required }
  FFirstLine    := 0;
  FCursorLine   := 0;
  FCursorPos    := 0;
  FSelStartPos  := FCursorPos;
  FSelEndPos    := 0;
  FSelStartLine := -1;
  FSelEndLine   := -1;
  FDrawOffset   := 0;

  Repaint;
end;

procedure TfpgMemo.BeginUpdate;
begin
  Inc(FUpdateCount);
end;

procedure TfpgMemo.EndUpdate;
begin
  if FUpdateCount > 0 then
    Dec(FUpdateCount);
  if FUpdateCount <= 0 then
  begin
    DoOnChange;
    Invalidate;
    RecalcLongestLine;
    UpdateScrollBars;
  end;
end;

function TfpgMemo.GetText: TfpgString;
var
  n: integer;
  s: TfpgString;
begin
  s := '';
  for n := 0 to LineCount-1 do
  begin
    if n > 0 then
      s := s + LineEnding;
    s := s + GetLineText(n);
  end;
  Result := s;
end;

procedure TfpgMemo.SetText(const AValue: TfpgString);
begin
  FLines.Clear;
  FLines.Text := AValue;
  FDrawOffset   := 0;
  FCursorPos    := 0;
  FCursorLine   := 0;
  FSelStartLine := FCursorLine;
  FSelStartPos  := FCursorPos;
  FSelEndLine   := -1;

  AdjustCursor;
  Repaint;
end;

finalization
  if Assigned(lDefaultDropHandler) then
    FreeAndNil(lDefaultDropHandler);

end.


{
    This unit is part of the fpGUI Toolkit project.

    Copyright (c) 2006 - 2026 by Graeme Geldenhuys.

    See the file COPYING.modifiedLGPL, included in this distribution,
    for details about redistributing fpGUI.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

    Description:
      Defines a Page Control and Tab Sheets.
}

unit fpg_tab;

{$I fpg_defines.inc}

{
  TODO:
    * Tab Styles (tab, button, flat button, angled)
    * Focus rectangle drawn on tabs itself
    * FindNextPage() must be implemented
}

interface

uses
  Classes,
  SysUtils,
  fpg_base,
  fpg_main,
  fpg_widget,
  fpg_button,
  fpg_menu;

type
  // forward declaration
  TfpgPageControl = class;

  TfpgTabOption   = (to_PMenuClose, to_PMenuShowAvailTabs);

  TfpgTabOptions = set of TfpgTabOption;


  TfpgTabSheet = class(TfpgWidget)
  private
    FPageControl: TfpgPageControl;
    FText: string;
    FTabVisible: boolean;
    FTabColor: TfpgColor;
    FTabTextColor: TfpgColor;
    function    GetPageControl: TfpgPageControl;
    function    GetPageIndex: Integer;
    function    GetText: string;
    procedure   SetPageIndex(const AValue: Integer);
    procedure   SetText(const AValue: string);
    procedure   SetPageControl(APageControl: TfpgPageControl);
    procedure   SetTabVisible(const AValue: boolean);
  protected
    procedure   HandlePaint; override;
    procedure   SetName(const NewName: TComponentName); override;
    function    IsHidden: Boolean; override;
  public
    constructor Create(AOwner: TComponent); override;
    constructor CreateWithTitle(AOwner: TComponent; const AText: TfpgString = ''); virtual;
    destructor  Destroy; override;
    procedure   AfterConstruction; override;
    property    PageIndex: Integer read GetPageIndex write SetPageIndex;
    property    PageControl: TfpgPageControl read FPageControl write SetPageControl;
    property    TabColor: Tfpgcolor read FTabColor write FTabColor;
    property    TabTextColor: TfpgColor read FTabTextColor write FTabTextColor;
  published
    property    BackgroundColor;
    property    Enabled;
    { Hides only the tab button. The sheet remains part of the page control and
      can still be activated in code via ActivePage. }
    property    TabVisible: boolean read FTabVisible write SetTabVisible default True;
    property    Text: string read GetText write SetText;
    property    OnPaint;
  end;


  TTabSheetChange = procedure(Sender: TObject; NewActiveSheet: TfpgTabSheet) of object;
  TTabSheetClosing = procedure(Sender: TObject; ATabSheet: TfpgTabSheet) of object;


  TfpgPageControl = class(TfpgWidget)
  private
    FActivePage: TfpgTabSheet;
    FMargin: integer;
    FFixedTabWidth: integer;
    FFixedTabHeight: Integer;
    FOnClosingTabSheet: TTabSheetClosing;
    FPages: TList;
    FActivePageIndex: integer;
    FOnChange: TTabSheetChange;
    FRightButton: TfpgButton;         // bottom/right
    FLeftButton: TfpgButton;          // left/top
    FFirstTabButton: TfpgTabSheet;    // when tabs don't fit in screen this is the first button on screen when tabs are scrolled
    FSortPages: boolean;
    FStyle: TfpgTabStyle;
    FTabPosition: TfpgTabPosition;
    FPopupMenu: TfpgPopupMenu;
    FTabOptions: TfpgTabOptions;
    FLastRClickPos: TfpgPoint;
    FUpdateCount: Integer;
    FActiveTabColor: TfpgColor;
    FActiveTabTextColor: TfpgColor;
    FFont: TfpgFontResourceBase;
    function    GetActivePageIndex: integer;
    function    GetFontDesc: string;
    function    GetPage(AIndex: integer): TfpgTabSheet;
    function    GetPageCount: Integer;
    procedure   InsertPage(var APage: TfpgTabSheet; SuppressOnChangeEvent: boolean = False);
    procedure   RemovePage(const APage: TfpgTabSheet);
    procedure   SetActivePageIndex(const AValue: integer);
    procedure   SetActivePage(const AValue: TfpgTabSheet);
    procedure   PositionTabSheets;
    procedure   PositionTabSheet(var APage: TfpgTabSheet);
    function    MaxButtonWidthSum: integer;
    function    MaxButtonHeightSum: integer;
    function    MaxButtonWidth: integer;
    function    ButtonHeight: integer;
    function    ButtonWidth(AText: string): integer;
    procedure   SetFixedTabWidth(const AValue: integer);
    procedure   SetFixedTabHeight(const AValue: integer);
    function    GetTabText(AText: string): string;
    procedure   LeftButtonClick(Sender: TObject);
    procedure   RightButtonClick(Sender: TObject);
    function    AdjacentVisiblePage(ACurrent: TfpgTabSheet; AForward: boolean): TfpgTabSheet;
    function    VisibleTabCount: integer;
    function    EffectiveTabPosition: TfpgTabPosition;
    procedure   ScrollTabs(AForward: boolean);
    procedure   TabVisibilityChanged(ATabSheet: TfpgTabSheet);
    procedure   SetFontDesc(AValue: string);
    procedure   SetSortPages(const AValue: boolean);
    procedure   SetStyle(const AValue: TfpgTabStyle);
    procedure   SetTabPosition(const AValue: TfpgTabPosition);
    procedure   DoPageChange(ATabSheet: TfpgTabSheet);
    procedure   DoTabSheetClosing(ATabSheet: TfpgTabSheet);
    procedure   DrawTab(const ATabSheet: TfpgTabSheet; const rect: TfpgRect; const ASelected: Boolean = False);
    procedure   pmCloseTab(Sender: TObject);
    function    GetActiveTabColor: TfpgColor;
    procedure   SetActiveTabColor(AValue: TfpgColor);
    function    GetActiveTabTextColor: TfpgColor;
    procedure   SetActiveTabTextColor(AValue: TfpgColor);
    function    CalcActiveTabRect(const ARect: TfpgRect): TfpgRect;
    function    GetFont: TfpgFontResourceBase;
  protected
    procedure   SetBackgroundColor(const AValue: TfpgColor); override;
    procedure   OrderSheets; // currently using bubblesort
    procedure   RePaintTitles; virtual;
    procedure   HandlePaint; override;
    procedure   HandleShow; override;
    procedure   HandleLMouseUp(x, y: integer; shiftstate: TShiftState); override;
    procedure   HandleRMouseUp(x, y: integer; shiftstate: TShiftState); override;
    procedure   HandleKeyPress(var keycode: word; var shiftstate: TShiftState; var consumed: boolean); override;
    procedure   HandleMouseScroll(x, y: integer; shiftstate: TShiftState; delta: smallint); override;
    procedure   HandleAlignments(const dwidth, dheight: TfpgCoord); override;
    procedure   RePaint; override;
  public
    constructor Create(AOwner: TComponent); override;
    destructor  Destroy; override;
    procedure   BeginUpdate;
    procedure   EndUpdate;
    function    TabSheetAtPos(const x, y: integer): TfpgTabSheet;
    { Returns the next (or previous) page after ACurrent, wrapping around.
      When ACheckTabVisible is True, pages with hidden tabs are skipped.
      Returns nil if no suitable page exists. }
    function    FindNextPage(ACurrent: TfpgTabSheet; AForward: boolean; ACheckTabVisible: boolean = True): TfpgTabSheet;
    { Activates the next (or previous) page with a visible tab, wrapping around. }
    procedure   SelectNextPage(AForward: boolean);
    function    AppendTabSheet(ATitle: string): TfpgTabSheet;
    procedure   RemoveTabSheet(ATabSheet: TfpgTabSheet);
    property    PageCount: Integer read GetPageCount;
    property    ActivePage: TfpgTabSheet read FActivePage write SetActivePage;
    property    Font: TfpgFontResourceBase read FFont;
    property    Pages[AIndex: integer]: TfpgTabSheet read GetPage;
    property    OnChange: TTabSheetChange read FOnChange write FOnChange;
    property    OnClosingTabSheet: TTabSheetClosing read FOnClosingTabSheet write FOnClosingTabSheet;
  published
    property    ActivePageIndex: integer read GetActivePageIndex write SetActivePageIndex default 0;
    property    ActiveTabColor: TfpgColor read GetActiveTabColor write SetActiveTabColor default clDefault;
    property    ActiveTabTextColor: TfpgColor read GetActiveTabTextColor write SetActiveTabTextColor default clDefault;
    property    Align;
    property    BackgroundColor;
    property    Enabled;
    property    FixedTabWidth: integer read FFixedTabWidth write SetFixedTabWidth default 0;
    property    FixedTabHeight: integer read FFixedTabHeight write SetFixedTabHeight default 0;
    property    FontDesc: string read GetFontDesc write SetFontDesc;
    property    Hint;
    property    Options: TfpgTabOptions read FTabOptions write FTabOptions;
    property    ParentShowHint;
    property    ShowHint;
    property    SortPages: boolean read FSortPages write SetSortPages default False;
    property    Style: TfpgTabStyle read FStyle write SetStyle default tsTabs;
    property    TabOrder;
    property    TabPosition: TfpgTabPosition read FTabPosition write SetTabPosition default tpTop;
    property    TextColor;
    property    OnMouseUp;
    property    OnShowHint;
  end;


implementation

uses
  fpg_stringutils;

// compare function used by FPages.Sort

function SortCompare(Item1, Item2: Pointer): integer;
begin
  Result := CompareText(TfpgTabSheet(Item1).Text, TfpgTabSheet(Item2).Text);
end;

{ TfpgTabSheet }

function TfpgTabSheet.GetPageControl: TfpgPageControl;
begin
  if Owner is TfpgPageControl then
    Result := TfpgPageControl(Owner)
  else
    Result := nil;
end;

function TfpgTabSheet.GetPageIndex: Integer;
begin
  if PageControl <> nil then
    Result := PageControl.FPages.IndexOf(Self)
  else
    Result := -1;
end;

function TfpgTabSheet.GetText: string;
begin
  Result := FText;
end;

procedure TfpgTabSheet.SetPageIndex(const AValue: Integer);
begin
  if PageControl <> nil then
  begin
    PageControl.FPages.Move(PageIndex, AValue);
    PageControl.RePaint;//Titles;
  end;
end;

procedure TfpgTabSheet.SetText(const AValue: string);
begin
  if FText = AValue then
    Exit;
  FText := AValue;
  if PageControl <> nil then
    PageControl.Invalidate;
end;

procedure TfpgTabSheet.HandlePaint;
begin
  inherited HandlePaint;
  Canvas.Clear(FBackgroundColor);
end;

procedure TfpgTabSheet.SetName(const NewName: TComponentName);
var
  old: String;
begin
  old := NewName;
  inherited SetName(NewName);
  if (csDesigning in ComponentState) then
  begin
    if (Text = '') or (Text = old) then
      Text := NewName;
  end;
end;

function TfpgTabSheet.IsHidden: Boolean;
begin
  Result := False;
  if Assigned(PageControl) then
    Result := PageControl.ActivePage <> Self;

  if not Result then
    Result := inherited IsHidden;
end;

constructor TfpgTabSheet.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FText := '';
  FTabVisible := True;
  FFocusable := True;
  FBackgroundColor := Parent.BackgroundColor;
  FTabColor  := Parent.BackgroundColor;
  FTextColor := Parent.TextColor;
  FTabTextColor := Parent.TextColor;
  FIsContainer := True;
end;

constructor TfpgTabSheet.CreateWithTitle(AOwner: TComponent; const AText: TfpgString);
begin
  Create(AOwner);
  FText := AText;
end;

destructor TfpgTabSheet.Destroy;
begin
  if FPageControl <> nil then
    FPageControl.RemovePage(self);
  inherited Destroy;
end;

procedure TfpgTabSheet.AfterConstruction;
begin
  if (Owner <> nil) and (Owner is TfpgPageControl) then
  begin
    FPageControl:=TfpgPageControl(Owner);
    FPageControl.InsertPage(self, True);
  end;
  inherited AfterConstruction;
end;

procedure TfpgTabSheet.SetPageControl(APageControl: TfpgPageControl);
begin
  FPageControl := APageControl;
  if APageControl <> nil then
    FPageControl.InsertPage(Self);
end;

procedure TfpgTabSheet.SetTabVisible(const AValue: boolean);
begin
  if FTabVisible = AValue then
    Exit;
  FTabVisible := AValue;
  if FPageControl <> nil then
    FPageControl.TabVisibilityChanged(Self);
end;


{ TfpgPageControl }

function TfpgPageControl.GetActivePageIndex: integer;
begin
  Result := FActivePageIndex;
end;

function TfpgPageControl.GetFontDesc: string;
begin
  if Assigned(FFont) and (FFont is TfpgFontResource) then
    Result := TfpgFontResource(FFont).FontDesc
  else
    Result := fpgStyle.TabFontDef.FontDesc;
end;

function TfpgPageControl.GetPage(AIndex: integer): TfpgTabSheet;
begin
  Result := nil;
  if (AIndex >= 0) and (AIndex < FPages.Count) then
    Result := TfpgTabSheet(FPages[AIndex]);
end;

function TfpgPageControl.GetPageCount: Integer;
begin
  Result := FPages.Count;
end;

procedure TfpgPageControl.InsertPage(var APage: TfpgTabSheet; SuppressOnChangeEvent: boolean = False);
begin
  if FPages.IndexOf(APage) <> -1 then
    Exit; { The page has already been added. }
  FPages.Add(APage);
  PositionTabSheets;
  { TODO: This behaviour could maybe be controlled by a Options property }
  if FPages.Count=1 then
  begin
    if SuppressOnChangeEvent then
      Loading;
    ActivePage := APage;
    if SuppressOnChangeEvent then
      Loaded;
  end;
end;

procedure TfpgPageControl.RemovePage(const APage: TfpgTabSheet);
var
  i: integer;
begin
  if APage = nil then
    Exit;
  if FPages.Count =0 then
    Exit;
  if FFirstTabButton = APage then
    FFirstTabButton := nil;

  if FPages.Count > 1 then
  begin
     i:=FPages.IndexOf(APage);
     FPages.Remove(APage);
    APage.PageControl:=nil;
    APage.Visible:=false;
    if i = ActivePageIndex then
    begin
      if i > FPages.Count-1 then
         ActivePage:=TfpgTabSheet(FPages.Last)
      else if i = 0 then
        ActivePage:= TfpgTabSheet(FPages.First)
      else
        ActivePage:=TfpgTabSheet(FPages[i]);
    end
    else if i < ActivePageIndex then
      ActivePage:=TfpgTabSheet(Pages[i-1]);
  end
  else
  begin
    FPages.Remove(APage);
    APage.PageControl := nil;
    APage.Visible := False;
    ActivePage := nil;
  end;
end;

procedure TfpgPageControl.SetActivePageIndex(const AValue: integer);
begin
  if FPages.Count = 0 then
    exit;
  if (AValue >= 0) and (AValue < FPages.Count) then
    ActivePage := TfpgTabSheet(FPages[AValue]);
end;

procedure TfpgPageControl.SetActivePage(const AValue: TfpgTabSheet);
begin
  if FActivePage = AValue then
    Exit;
  FActivePage := AValue;
  ActiveWidget := AValue;
  if AValue <> nil then
    FActivePageIndex := FPages.IndexOf(AValue);
  RePaint;
  DoPageChange(FActivePage);
end;

procedure TfpgPageControl.PositionTabSheets;
var
  i: integer;
  t: TfpgTabSheet;
begin
  for i := 0 to FPages.Count-1 do
  begin
    t := TfpgTabSheet(FPages[i]);
    PositionTabSheet(t);
    { Don't set anchors - we manually position tab sheets in PositionTabSheet.
      Setting anchors would cause inherited HandleAlignments to also resize,
      creating a double-resize conflict that causes flicker during continuous resize. }
  end;
end;

procedure TfpgPageControl.PositionTabSheet(var APage: TfpgTabSheet);
var
  r: TRect;
  w: integer;
  h: integer;
  lLeft, lTop: integer;
  lTabPos: TfpgTabPosition;
begin
  // PageControl has bevelled edges in some themes
  r := fpgStyle.GetControlFrameBorders;
  lTabPos := EffectiveTabPosition;

  { Calculate Width and Height }
  if lTabPos in [tpTop, tpBottom] then
  begin
    w := ActualWidth - (FMargin*2) - r.Left - r.Right;
    h := ActualHeight - ButtonHeight - (FMargin*2) - r.Top - r.Bottom;
  end
  else if lTabPos in [tpLeft, tpRight] then
  begin
    w := ActualWidth - MaxButtonWidth - (FMargin*2) - r.Left - r.Right;
    h := ActualHeight - (FMargin*2) - r.Top - r.Bottom;
  end
  else
  begin   // tpNone
    w := ActualWidth - (FMargin*2) - r.Left - r.Right;
    h := ActualHeight - (FMargin*2) - r.Top - r.Bottom;
  end;

  { Calculate Top and Left }
  if lTabPos = tpTop then
  begin
    lLeft := FMargin + r.Left;
    lTop  := ButtonHeight + FMargin + r.Top;
  end
  else if lTabPos = tpBottom then
  begin
    lLeft := FMargin + r.Left;
    lTop  := FMargin + r.Top;
  end
  else if lTabPos = tpLeft then
  begin
    lLeft := MaxButtonWidth + FMargin + r.Left;
    lTop  := FMargin + r.Top;
  end
  else if lTabPos = tpRight then
  begin
    lLeft := FMargin + r.Left;
    lTop  := FMargin + r.Top;
  end
  else // tpNone
  begin
    lLeft := FMargin + r.Left;
    lTop  := FMargin + r.Top;
  end;

  { Only update position/size if they have changed - prevents cascading resize events }
  if (APage.Left <> lLeft) or (APage.Top <> lTop) or
     (APage.Width <> w) or (APage.Height <> h) then
  begin
    APage.Left   := lLeft;
    APage.Top    := lTop;
    APage.Width  := w;
    APage.Height := h;
    APage.UpdatePosition; { Internal state is now resolved }
  end;
end;

function TfpgPageControl.MaxButtonWidthSum: integer;
var
  i: integer;
  t: TfpgTabSheet;
begin
  Result := 0;

  for i := 0 to FPages.Count-1 do
  begin
    t := TfpgTabSheet(FPages[i]);
    if t.TabVisible then
      Result := Result + ButtonWidth(t.Text);
  end;
end;

function TfpgPageControl.MaxButtonHeightSum: integer;
begin
  Result := VisibleTabCount * ButtonHeight;
end;

function TfpgPageControl.MaxButtonWidth: integer;
var
  t: TfpgTabSheet;
  i: integer;
begin
  Result := 0;
  if FixedTabWidth > 0 then
  begin
    Result := FixedTabWidth;
  end
  else
  begin
    for i := 0 to FPages.Count-1 do
    begin
      t := TfpgTabSheet(FPages[i]);
      if t.TabVisible and (ButtonWidth(t.Text) > Result) then
        Result := ButtonWidth(t.Text);
    end;
  end;
end;

function TfpgPageControl.ButtonHeight: integer;
begin
  if FFixedTabHeight > 0 then
    Result := FFixedTabHeight
  else
    { Style's tab height (font height + DPI-scaled padding), adjusted for the
      font the tabs are actually drawn with when FontDesc overrides it. }
    Result := fpgStyle.GetDefaultTabHeight - fpgStyle.GetTabFont.GetHeight + GetFont.GetHeight;
end;

function TfpgPageControl.ButtonWidth(AText: string): integer;
var
  f: TfpgFontResourceBase;
begin
  if FFixedTabWidth > 0 then
    result := FFixedTabWidth
  else
  begin
    f := GetFont;
    { Text width + DPI-scaled horizontal padding (6px left + 6px right at 96 DPI) }
    result := f.GetTextWidth(AText) + Round(12 * fpgApplication.Screen_dpi / 96);
  end;
end;

procedure TfpgPageControl.SetFixedTabWidth(const AValue: integer);
begin
  if FFixedTabWidth = AValue then
    Exit;
  if AValue >= 5 then
  begin
    FFixedTabWidth := AValue;
    PositionTabSheets;
    RePaint;
  end;
end;

procedure TfpgPageControl.SetFixedTabHeight(const AValue: integer);
begin
  if FFixedTabHeight = AValue then
    Exit;
  if AValue >= 5 then
  begin
    FFixedTabHeight := AValue;
    PositionTabSheets;
    RePaint;
  end;
end;

function TfpgPageControl.GetTabText(AText: string): string;
var
  s, s1: string;
  i: integer;
  f: TfpgFontResourceBase;
begin
  Result  := AText;
  s       := AText;
  s1      := '';
  i       := 1;
  if FFixedTabWidth > 0 then
  begin
    f := GetFont;
    while f.GetTextWidth(s1) < (FFixedTabWidth-10) do
    begin
      if Length(s1) = Length(s) then
        Break;
      s1 := UTF8Copy(s, 1, i);
      inc(i);
    end;
    if f.GetTextWidth(s1) > (FFixedTabWidth-10) then
      UTF8Delete(s1, UTF8Length(s1), 1);
    if Length(s1) > 0 then
      s1 := Trim(s1);
    Result := s1;
  end;
end;

procedure TfpgPageControl.LeftButtonClick(Sender: TObject);
begin
  ScrollTabs(False);
end;

procedure TfpgPageControl.RightButtonClick(Sender: TObject);
begin
  ScrollTabs(True);
end;

function TfpgPageControl.FindNextPage(ACurrent: TfpgTabSheet; AForward: boolean;
  ACheckTabVisible: boolean): TfpgTabSheet;
var
  lStart: integer;
  i: integer;
begin
  Result := nil;
  if FPages.Count = 0 then
    Exit;
  lStart := FPages.IndexOf(ACurrent);
  if lStart = -1 then
  begin
    if AForward then
      lStart := FPages.Count-1
    else
      lStart := 0;
  end;
  i := lStart;
  repeat
    if AForward then
    begin
      Inc(i);
      if i = FPages.Count then
        i := 0;
    end
    else
    begin
      if i = 0 then
        i := FPages.Count;
      Dec(i);
    end;
    if (not ACheckTabVisible) or TfpgTabSheet(FPages[i]).TabVisible then
    begin
      Result := TfpgTabSheet(FPages[i]);
      Exit;
    end;
  until i = lStart;
end;

procedure TfpgPageControl.SelectNextPage(AForward: boolean);
var
  lPage: TfpgTabSheet;
begin
  lPage := FindNextPage(ActivePage, AForward);
  if lPage <> nil then
    ActivePage := lPage;
end;

{ Like FindNextPage, but never wraps around. Used for scrolling the tab strip
  and choosing a replacement when the active tab is hidden. }
function TfpgPageControl.AdjacentVisiblePage(ACurrent: TfpgTabSheet; AForward: boolean): TfpgTabSheet;
var
  i: integer;
begin
  Result := nil;
  i := FPages.IndexOf(ACurrent);
  if i = -1 then
    Exit;
  if AForward then
  begin
    for i := i+1 to FPages.Count-1 do
      if TfpgTabSheet(FPages[i]).TabVisible then
        Exit(TfpgTabSheet(FPages[i]));
  end
  else
  begin
    for i := i-1 downto 0 do
      if TfpgTabSheet(FPages[i]).TabVisible then
        Exit(TfpgTabSheet(FPages[i]));
  end;
end;

function TfpgPageControl.VisibleTabCount: integer;
var
  i: integer;
begin
  Result := 0;
  for i := 0 to FPages.Count-1 do
    if TfpgTabSheet(FPages[i]).TabVisible then
      Inc(Result);
end;

{ When no tab is visible the tab strip collapses, so the page control lays
  out and paints as if TabPosition were tpNone. }
function TfpgPageControl.EffectiveTabPosition: TfpgTabPosition;
begin
  if (FTabPosition <> tpNone) and (VisibleTabCount = 0) then
    Result := tpNone
  else
    Result := FTabPosition;
end;

procedure TfpgPageControl.ScrollTabs(AForward: boolean);
var
  lPage: TfpgTabSheet;
begin
  if FFirstTabButton = nil then
    Exit;
  lPage := AdjacentVisiblePage(FFirstTabButton, AForward);
  if lPage <> nil then
  begin
    FFirstTabButton := lPage;
    RePaint;
  end;
end;

procedure TfpgPageControl.TabVisibilityChanged(ATabSheet: TfpgTabSheet);
var
  lPage: TfpgTabSheet;
begin
  { Hiding the active tab activates the nearest visible tab. If none is
    visible, ActivePage is kept (supports wizard-style page controls). }
  if (not ATabSheet.TabVisible) and (ATabSheet = FActivePage) then
  begin
    lPage := AdjacentVisiblePage(ATabSheet, True);
    if lPage = nil then
      lPage := AdjacentVisiblePage(ATabSheet, False);
    if lPage <> nil then
      ActivePage := lPage;
  end;
  { The tab strip size may have changed (widest tab, or strip collapsed). }
  PositionTabSheets;
  RePaint;
end;

procedure TfpgPageControl.SetFontDesc(AValue: string);
begin
  FFont := fpgApplication.FontManager.GetFont(AValue);
  { Tab sizes depend on the font, so the sheets may need to move. }
  PositionTabSheets;
  RePaint;
end;

procedure TfpgPageControl.SetSortPages(const AValue: boolean);
begin
  if FSortPages = AValue then
    Exit;
  FSortPages := AValue;
  RePaint;
end;

procedure TfpgPageControl.SetStyle(const AValue: TfpgTabStyle);
begin
  if FStyle = AValue then
    Exit;
  FStyle := AValue;
  Invalidate;
end;

procedure TfpgPageControl.SetTabPosition(const AValue: TfpgTabPosition);
begin
  if FTabPosition = AValue then
    Exit;
  FTabPosition := AValue;
  if FTabPosition = tpNone then
  begin
    FLeftButton.Visible := False;
    FRightButton.Visible := False;
  end;
  PositionTabSheets;
  RePaint;
end;

procedure TfpgPageControl.DoPageChange(ATabSheet: TfpgTabSheet);
begin
  if (csLoading in ComponentState) then
    Exit;
  if (csDesigning in ComponentState) then
    Exit;
  if Assigned(FOnChange) then
    FOnChange(self, ATabSheet);
end;

procedure TfpgPageControl.DoTabSheetClosing(ATabSheet: TfpgTabSheet);
begin
  if (csLoading in ComponentState) then
    Exit;
  if (csDesigning in ComponentState) then
    Exit;
  if Assigned(FOnClosingTabSheet) then
    FOnClosingTabSheet(self, ATabSheet);
end;

procedure TfpgPageControl.DrawTab(const ATabSheet: TfpgTabSheet; const rect: TfpgRect; const ASelected: Boolean = False);
var
  r: TfpgRect;
  lParams: TfpgStyleDrawTab;
begin
  if not Assigned(ATabSheet) then
    raise Exception.Create('DrawTab parameter error. ATabSheet may not be nil.');

  r := rect;

  if ASelected then
  begin
    r.Height -= 1;
    if TabPosition = tpBottom then
      r.Top += 1;
  end;

  lParams.TabSheet := ATabSheet;
  lParams.TabPosition := TabPosition;
  lParams.TabRect := r;
  lParams.IsSelected := ASelected;
  fpgStyle.DrawPageControlTab(Canvas, lParams);
end;

procedure TfpgPageControl.pmCloseTab(Sender: TObject);
var
  ts: TfpgTabSheet;
begin
  ts := TabSheetAtPos(FLastRClickPos.x, FLastRClickPos.y);
  if not Assigned(ts) then
    ts := ActivePage;
  if ts = nil then
    exit;
  RemovePage(ts);
  DoTabSheetClosing(ts);
  ts.Free;
end;

function TfpgPageControl.GetActiveTabColor: TfpgColor;
begin
  Result := FActiveTabColor;
end;

procedure TfpgPageControl.SetActiveTabColor(AValue: TfpgColor);
begin
  if FActiveTabColor <> AValue then
  begin
    FActiveTabColor := AValue;
    RePaint;
  end;
end;

function TfpgPageControl.GetActiveTabTextColor: TfpgColor;
begin
  Result := FActiveTabTextColor;
end;

procedure TfpgPageControl.SetActiveTabTextColor(AValue: TfpgColor);
begin
  if FActiveTabTextColor <> AValue then
  begin
    FActiveTabTextColor := AValue;
    RePaint;
  end;
end;

function TfpgPageControl.CalcActiveTabRect(const ARect: TfpgRect): TfpgRect;
var
  border: TRect;
begin
  border := fpgStyle.GetTabBorders;
  Result := ARect;
  Result.InflateRect(border.Left, border.Top);
end;

function TfpgPageControl.GetFont: TfpgFontResourceBase;
begin
  if Assigned(FFont) then
    Result := FFont
  else
    Result := fpgStyle.GetTabFont;
end;

procedure TfpgPageControl.SetBackgroundColor(const AValue: TfpgColor);
var
  lWasMatch: boolean;
begin
  lWasMatch := FBackgroundColor = FActiveTabColor;
  inherited SetBackgroundColor(AValue);
  if lWasMatch then
    ActiveTabColor := FBackgroundColor;
end;

procedure TfpgPageControl.OrderSheets;
begin
  FPages.Sort(@SortCompare);
  FActivePageIndex := FPages.IndexOf(ActivePage);
end;

procedure TfpgPageControl.RePaintTitles;
var
  TabW, TabH: Integer;
  r2: TfpgRect;
  r3: TfpgRect;
  h: TfpgTabSheet;
  lp: integer;
  toffset: integer;
  lTxtFlags: TfpgTextFlags;
  lTabPos: TfpgTabPosition;
  lActiveTabShown: boolean;  // True when r3 holds the active tab's rect

  procedure ApplyCorrectTabTextColorToCanvas(ATab: TfpgTabSheet);
  begin
    if ActiveTabTextColor = clDefault then
      Canvas.SetTextColor(ATab.TabTextColor)
    else
      Canvas.SetTextColor(ActiveTabTextColor);
  end;

begin
  if not WindowAllocated then
    Exit;

  if PageCount = 0 then
    Exit;

  TabW := FixedTabWidth;
  TabH := ButtonHeight;
  h := TfpgTabSheet(FPages.First);
  if h = nil then
    Exit;

  Canvas.SetTextColor(TextColor);
  Canvas.SetFont(GetFont);
  lTxtFlags := [];
  if not Enabled then
    Include(lTxtFlags, txtDisabled);
  lTabPos := EffectiveTabPosition;
  lActiveTabShown := False;
  r3.SetRect(0, 0, 0, 0);

  if lTabPos = tpNone then
  begin
    FLeftButton.Visible := False;
    FRightButton.Visible := False;
  end;

  if lTabPos in [tpTop, tpBottom] then
  begin
    if MaxButtonWidthSum > (ActualWidth-(FMargin*2)) then
    begin
      if FFirstTabButton = nil then
        FFirstTabButton := h
      else
        h := FFirstTabButton;
      if lTabPos = tpTop then
      begin
        FLeftButton.Left := ActualWidth - (FRightButton.Width * 2);
        FLeftButton.Top := FMargin;
        FLeftButton.Width := FRightButton.Height;
        FLeftButton.Height := FRightButton.Height;
        FRightButton.Left := ActualWidth - FRightButton.Width;
        FRightButton.Top := FMargin;
        FRightButton.Width := FRightButton.Height;
        FRightButton.Height := FRightButton.Height;
      end
      else
      begin
        FLeftButton.Left := ActualWidth - (FRightButton.Width * 2);
        FLeftButton.Top := ActualHeight - ButtonHeight - FMargin;
        FLeftButton.Width := FRightButton.Height;
        FLeftButton.Height := FRightButton.Height;
        FRightButton.Left := ActualWidth - FRightButton.Width;
        FRightButton.Top := ActualHeight - ButtonHeight - FMargin;
        FRightButton.Width := FRightButton.Height;
        FRightButton.Height := FRightButton.Height;
      end;
      FLeftButton.Visible   := True;
      FRightButton.Visible  := True;
    end
    else
    begin
      FLeftButton.Visible   := False;
      FRightButton.Visible  := False;
    end;
  end;

  if lTabPos in [tpLeft, tpRight] then
  begin
    if MaxButtonHeightSum > (ActualHeight-(FMargin*2)) then
    begin
      if FFirstTabButton = nil then
        FFirstTabButton := h
      else
        h := FFirstTabButton;
      if lTabPos = tpLeft then
      begin
        FLeftButton.Left := MaxButtonWidth - (FRightButton.Width * 2);
        FLeftButton.Top := ActualHeight - ButtonHeight - FMargin;
        FLeftButton.Width := FRightButton.Height;
        FLeftButton.Height := FRightButton.Height;
        FRightButton.Left := MaxButtonWidth - FRightButton.Width;
        FRightButton.Top := ActualHeight - ButtonHeight - FMargin;
        FRightButton.Width := FRightButton.Height;
        FRightButton.Height := FRightButton.Height;
      end
      else
      begin
        FLeftButton.Left := ActualWidth - MaxButtonWidth;
        FLeftButton.Top := ActualHeight - ButtonHeight - FMargin;
        FLeftButton.Width := FRightButton.Height;
        FLeftButton.Height := FRightButton.Height;
        FRightButton.Left := ActualWidth - MaxButtonWidth + FRightButton.Width;
        FRightButton.Top := ActualHeight - ButtonHeight - FMargin;
        FRightButton.Width := FRightButton.Height;
        FRightButton.Height := FRightButton.Height;
      end;
      FLeftButton.Visible   := True;
      FRightButton.Visible  := True;
    end
    else
    begin
      FLeftButton.Visible   := False;
      FRightButton.Visible  := False;
    end;
  end;

  case lTabPos of
    tpNone:
      begin
        while h <> nil do
        begin
          if h <> ActivePage then
            h.Visible:=false
          else
            h.Visible:=True;
          { Position and size are set by PositionTabSheets called from HandleAlignments }
          if h <> TfpgTabSheet(FPages.Last) then
            h := TfpgTabSheet(FPages[FPages.IndexOf(h)+1])
          else
            h := nil;
        end;
        r2.Left    := 0;
        r2.Top     := 0;
        r2.Width   := ActualWidth;
        r2.Height  := ActualHeight;
        fpgStyle.DrawPageControlBody(Canvas, r2);
      end;

    tpBottom:
      begin
        lTxtFlags += [txtHCenter, txtVCenter];
        lp := 0;
        r2.SetRect(2, ActualHeight - ButtonHeight, 50, TabH-2);
        while h <> nil do
        begin
          if h <> ActivePage then
          begin
            toffset := 1;
            h.Visible := False;
          end
          else
          begin
            toffset := 2;
            h.Visible := True;
            { Position and size are set by PositionTabSheets called from HandleAlignments }
          end;
          // paint tab button
          if h.TabVisible then
          begin
            r2.Width := ButtonWidth(h.Text);
            if h = ActivePage then
            begin
              r3 := CalcActiveTabRect(r2);
              lActiveTabShown := True;
            end
            else
            begin
              DrawTab(h, r2, False);
              // paint text on non-active tabs
              Canvas.SetTextColor(h.TabTextColor);
              Canvas.DrawText(r2.Left, r2.Top, r2.Width, r2.Height, GetTabText(h.Text), lTxtFlags);
            end;
            r2.Left := r2.Left + r2.Width;
            lp := lp + ButtonWidth(h.Text);
          end;
          if h <> TfpgTabSheet(FPages.Last) then
            h := TfpgTabSheet(FPages[FPages.IndexOf(h)+1])
          else
            h := nil;
        end;
        // Draw Page Control body rectangle (client area)
        r2.Left    := 0;
        r2.Top     := 0;
        r2.Width   := ActualWidth;
        r2.Height  := ActualHeight - TabH;
        fpgStyle.DrawPageControlBody(Canvas, r2);

        // Draw text of ActivePage, because we didn't before.
        if lActiveTabShown then
        begin
          h := self.ActivePage;
          DrawTab(h, r3, True);
          ApplyCorrectTabTextColorToCanvas(h);
          Canvas.DrawText(r3.Left, r3.Top, r3.Width, r3.Height, ActivePage.Text, lTxtFlags);
        end;
      end;

    tpTop:
      begin
        lTxtFlags += [txtHCenter, txtVCenter];
        lp := 0;
        r2.SetRect(2, 2, 50, TabH);
        while h <> nil do
        begin
          if h <> ActivePage then
          begin
            toffset := 4;
            h.Visible := False;
          end
          else
          begin
            toffset := 2;
            h.Visible := True;
            { Position and size are set by PositionTabSheets called from HandleAlignments }
          end;
          // paint tab button
          if h.TabVisible then
          begin
            r2.Width := ButtonWidth(h.Text);
            if h = ActivePage then
            begin
              r3 := CalcActiveTabRect(r2);
              lActiveTabShown := True;
            end
            else
            begin
              DrawTab(h, r2, False);
              // paint text on non-active tabs
              Canvas.SetTextColor(h.TabTextColor);
              Canvas.DrawText(r2.Left, r2.Top, r2.Width, r2.Height, GetTabText(h.Text), lTxtFlags);
            end;
            r2.Left := r2.Left + r2.Width;
            lp := lp + ButtonWidth(h.Text);
          end;
          if h <> TfpgTabSheet(FPages.Last) then
            h := TfpgTabSheet(FPages[FPages.IndexOf(h)+1])
          else
            h := nil;
        end;
        // Draw Page Control body rectangle (client area)
        r2.Left    := 0;
        r2.Top     := r2.Top + r2.Height-2;
        r2.Width   := ActualWidth;
        r2.Height  := ActualHeight - r2.Height;
        fpgStyle.DrawPageControlBody(Canvas, r2);

        // Draw text of ActivePage, because we didn't before.
        if lActiveTabShown then
        begin
          h := self.ActivePage;
          DrawTab(h, r3, True);
          ApplyCorrectTabTextColorToCanvas(h);
          Canvas.DrawText(r3.Left, r3.Top, r3.Width, r3.Height, ActivePage.Text, lTxtFlags);
        end;
      end;

    tpRight:
      begin
        lTxtFlags += [txtVCenter, txtLeft];
        lp := 0;
        TabW := MaxButtonWidth;
        r2.SetRect(ActualWidth - 2 - TabW, 2, TabW, TabH);
        while h <> nil do
        begin
          if h <> ActivePage then
          begin
            toffset := 4;
            h.Visible := False;
          end
          else
          begin
            toffset := 2;
            h.Visible := True;
            { Position and size are set by PositionTabSheets called from HandleAlignments }
          end;
          // paint tab button
          if h.TabVisible then
          begin
            if h = ActivePage then
            begin
              r3 := CalcActiveTabRect(r2);
              lActiveTabShown := True;
            end
            else
            begin
              DrawTab(h, r2, False);
              // paint text on non-active tabs
              Canvas.SetTextColor(h.TabTextColor);
              Canvas.DrawText(r2.left+toffset, r2.Top, r2.Width, r2.Height, GetTabText(h.Text), lTxtFlags);
            end;
            r2.Top += r2.Height;
            lp := r2.Top;
          end;
          if h <> TfpgTabSheet(FPages.Last) then
            h := TfpgTabSheet(FPages[FPages.IndexOf(h)+1])
          else
            h := nil;
        end;
        // Draw Page Control body rectangle (client area)
        r2.Left    := 0;
        r2.Top     := 0;
        r2.Width   := ActualWidth - TabW;
        r2.Height  := ActualHeight;
        fpgStyle.DrawPageControlBody(Canvas, r2);

        // Draw text of ActivePage, because we didn't before.
        if lActiveTabShown then
        begin
          h := self.ActivePage;
          DrawTab(h, r3, True);
          ApplyCorrectTabTextColorToCanvas(h);
          Canvas.DrawText(r3.left+toffset, r3.Top, r3.Width, r3.Height, ActivePage.Text, lTxtFlags);
        end;
      end;

    tpLeft:
      begin
        lTxtFlags += [txtVCenter, txtLeft];
        lp := 0;
        TabW := MaxButtonWidth;
        r2.SetRect(2, 2, TabW, TabH);
        while h <> nil do
        begin
          if h <> ActivePage then
          begin
            toffset := 4;
            h.Visible := False;
          end
          else
          begin
            toffset := 2;
            h.Visible := True;
            { Position and size are set by PositionTabSheets called from HandleAlignments }
          end;
          // paint tab button
          if h.TabVisible then
          begin
            if h = ActivePage then
            begin
              r3 := CalcActiveTabRect(r2);
              lActiveTabShown := True;
            end
            else
            begin
              DrawTab(h, r2, False);
              // paint text on non-active tabs
              Canvas.SetTextColor(h.TabTextColor);
              Canvas.DrawText(r2.left+toffset, r2.Top, r2.Width, r2.Height, GetTabText(h.Text), lTxtFlags);
            end;
            r2.Top += r2.Height;
            lp := r2.Top;
          end;
          if h <> TfpgTabSheet(FPages.Last) then
            h := TfpgTabSheet(FPages[FPages.IndexOf(h)+1])
          else
            h := nil;
        end;
        // Draw Page Control body rectangle (client area)
        r2.Left    := TabW;
        r2.Top     := 0;
        r2.Width   := ActualWidth - TabW;
        r2.Height  := ActualHeight;
        fpgStyle.DrawPageControlBody(Canvas, r2);

        // Draw text of ActivePage, because we didn't before.
        if lActiveTabShown then
        begin
          h := self.ActivePage;
          DrawTab(h, r3, True);
          ApplyCorrectTabTextColorToCanvas(h);
          Canvas.DrawText(r3.left+toffset, r3.Top, r3.Width, r3.Height, ActivePage.Text, lTxtFlags);
        end;
      end;
  end; { case }

end;

procedure TfpgPageControl.HandlePaint;
begin
  inherited HandlePaint;
  if SortPages then
    OrderSheets;
  fpgStyle.DrawTabBackground(Canvas, BackgroundColor);

  // To make it more visible in the UI Designer
  if csDesigning in ComponentState then
  begin
    Canvas.SetColor(clInactiveWgFrame);
    Canvas.DrawRectangle(0, 0, ActualWidth, ActualHeight);
    if PageCount = 0 then
    begin
      Canvas.SetTextColor(clText1);
      Canvas.DrawString(2, 2, Name + ': ' + Classname);
    end;
  end;
  RePaintTitles;
end;

procedure TfpgPageControl.HandleShow;
begin
  inherited HandleShow;
  FLeftButton.Visible := False;
  FRightButton.Visible := False;
end;

procedure TfpgPageControl.HandleLMouseUp(x, y: integer; shiftstate: TShiftState);
var
  ts: TfpgTabSheet;
begin
  ts := TfpgTabSheet(FPages.First);
  if ts = nil then
    exit; { This means there are no tabs }

  ts := TabSheetAtPos(x, y);

  if Assigned(ts) then
    ActivePage := ts;

  inherited HandleLMouseUp(x, y, shiftstate);
end;

procedure TfpgPageControl.HandleRMouseUp(x, y: integer; shiftstate: TShiftState);
var
  ts: TfpgTabSheet;
  s: TfpgString;
begin
  inherited HandleRMouseUp(x, y, shiftstate);

  { store the position for later usage }
  FLastRClickPos := fpgPoint(x,y);

  if to_PMenuClose in FTabOptions then
  begin
    ts := TabSheetAtPos(x, y);
    {$NOTE TODO: This text needs to become a resource string }
    if Assigned(ts) then
      s := Format('Close "%s" Tab', [ts.Text])
    else
      s := 'Close Tab';

    if not Assigned(FPopupMenu) then
    begin
      FPopupMenu := TfpgPopupMenu.Create(self);
      FPopupMenu.AddMenuItem(s, '', @pmCloseTab);
    end
    else
    begin
      FPopupMenu.MenuItem(0).Text := s;    { This is dangerous but works for now }
    end;
    FPopupMenu.ShowAt(self, x, y);
  end;
end;

procedure TfpgPageControl.HandleKeyPress(var keycode: word;
  var shiftstate: TShiftState; var consumed: boolean);
begin
  if (shiftstate = [ssCtrl]) and (keycode = keyTab) then
  begin
    consumed := True;
    SelectNextPage(True);   // wraps back to the front
  end
  else if (shiftstate = [ssCtrl, ssShift]) and (keycode = keyTab) then
  begin
    consumed := True;
    SelectNextPage(False);  // wraps back to the end
  end;

  if not consumed then
    inherited HandleKeyPress(keycode, shiftstate, consumed);
end;

procedure TfpgPageControl.HandleMouseScroll(x, y: integer; shiftstate: TShiftState; delta: smallint);
begin
  if FFirstTabButton = nil then
  begin
    inherited HandleMouseScroll(x, y, shiftstate, delta);
    Exit;
  end;

  { delta > 0 scrolls right (horizontal strip) or down (vertical strip) }
  if EffectiveTabPosition <> tpNone then
    ScrollTabs(delta > 0);
end;

procedure TfpgPageControl.HandleAlignments(const dwidth, dheight: TfpgCoord);
begin
  { Reposition tab sheets when PageControl resizes }
  if (dwidth <> 0) or (dheight <> 0) then
    PositionTabSheets;
  { Now let base class handle alignments for all children }
  inherited HandleAlignments(dwidth, dheight);
end;

procedure TfpgPageControl.RePaint;
begin
  if FUpdateCount > 0 then
    Exit;
  inherited RePaint;
end;

constructor TfpgPageControl.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FPages  := TList.Create;
  Width   := 150;
  Height  := 100;
  FIsContainer := True;
  FTabOptions  := [];
  FActivePageIndex := 0;
  FFont := nil;
  FTextColor        := Parent.TextColor;
  FBackgroundColor  := Parent.BackgroundColor;
  FActiveTabColor   := clDefault;
  FActiveTabTextColor := clDefault;
  FFocusable        := True;
  FOnChange         := nil;
  FFixedTabWidth    := 0;
  FFixedTabHeight   := 0;
  FFirstTabButton   := nil;
  FStyle            := tsTabs;
  FTabPosition      := tpTop;
  FMargin           := 1;
  FSortPages        := False;

  FLeftButton := TfpgButton.Create(self);
  FLeftButton.Text      := '<';
  FLeftButton.Height    := 20;
  FLeftButton.Width     := 20;
  FLeftButton.OnClick   := @LeftButtonClick;

  FRightButton := TfpgButton.Create(self);
  FRightButton.Text     := '>';
  FRightButton.Height   := 20;
  FRightButton.Width    := 20;
  FRightButton.OnClick  := @RightButtonClick;
end;

destructor TfpgPageControl.Destroy;
var i: integer;
begin
  FOnChange := nil;
  for i:=0 to FPages.Count-1 do
    TfpgTabSheet(FPages[i]).PageControl:=nil;
  FPages.Free;
  ActiveWidget := nil;
  FFirstTabButton := nil;
  FFont := nil;
  inherited Destroy;
end;

procedure TfpgPageControl.BeginUpdate;
begin
  Inc(FUpdateCount);
end;

procedure TfpgPageControl.EndUpdate;
begin
  Dec(FUpdateCount);
  if FUpdateCount <= 0 then
    RePaint;
end;

function TfpgPageControl.TabSheetAtPos(const x, y: integer): TfpgTabSheet;
var
  h: TfpgTabSheet;
  lp: integer;  // left position
  bw: integer;  // button width
  bh: integer;  // button height
  p1, p2: integer;    // tab boundaries for mouse click to take affect
  lTabPos: TfpgTabPosition;
begin
  Result := nil;
  lTabPos := EffectiveTabPosition;
  if lTabPos = tpNone then
    Exit; { no tab strip, so no tabs to hit }
  h := TfpgTabSheet(FPages.First);
  lp := FMargin;

  case lTabPos of
    tpTop:
      begin
        p1 := FMargin;
        p2 := ButtonHeight;
      end;

    tpBottom:
      begin
        p1 := ActualHeight - FMargin - ButtonHeight;
        p2 := ActualHeight - FMargin;
      end;

    tpRight:
      begin
        p1 := ActualWidth - MaxButtonWidth;
        p2 := ActualWidth;
      end;

    tpLeft:
      begin
        p1 := FMargin;
        p2 := FMargin + MaxButtonWidth;
      end;
  end;

  if lTabPos in [tpTop, tpBottom] then
  begin
    if MaxButtonWidthSum > (ActualWidth-(FMargin*2)) then
      h := FFirstTabButton;
    if (y > p1) and (y < p2) then
    begin
       while h <> nil do
       begin
          if h.TabVisible then
          begin
            bw := ButtonWidth(h.Text);  // initialize button width
            if (x > lp) and (x < lp + bw) then
            begin
              Result := h;
              exit;
            end;  { if }
            lp := lp + bw;
          end;
          if h <> TfpgTabSheet(FPages.Last) then
            h := TfpgTabSheet(FPages[FPages.IndexOf(h)+1])
          else
            h := nil;
       end;  { while }
    end;  { if }
  end;

  if lTabPos in [tpLeft, tpRight] then
  begin
    bh := ButtonHeight;  // initialize button height
    if MaxButtonHeightSum > (ActualHeight-(FMargin*2)) then
      h := FFirstTabButton;
    if (x > p1) and (x < p2) then
    begin
      while h <> nil do
      begin
        if h.TabVisible then
        begin
          if (y > lp) and (y < lp + bh) then
          begin
            Result := h;
            exit;
          end;  { if }
          lp := lp + bh;
        end;
        if h <> TfpgTabSheet(FPages.Last) then
          h := TfpgTabSheet(FPages[FPages.IndexOf(h)+1])
        else
          h := nil;
      end;  { while }
    end;  { if }
  end;
end;

function TfpgPageControl.AppendTabSheet(ATitle: string): TfpgTabSheet;
begin
  Result := TfpgTabSheet.Create(self);
  Result.Text := ATitle;
  InsertPage(Result);
end;

procedure TfpgPageControl.RemoveTabSheet(ATabSheet: TfpgTabSheet);
begin
  RemovePage(ATabSheet);
  DoTabSheetClosing(ATabSheet);
end;

end.


unit tcpagecontrol;

{$mode objfpc}{$H+}

{ Tests for TfpgPageControl and TfpgTabSheet.

  TTestActivePageIndex covers range checking of ActivePageIndex.
  TTestTabFont covers tab sizing honouring TfpgPageControl.FontDesc.
  TTestTabVisible covers TfpgTabSheet.TabVisible (GitHub issue #140).
  TabVisible hides the tab button only; the sheet itself remains part of the
  page control. Semantics follow Delphi's TTabSheet.TabVisible:
    - hiding the active tab activates the nearest visible tab
    - when no tabs are visible, ActivePage is kept and may still be changed
      in code (the "wizard" pattern), and the tab strip takes no space
    - hidden tabs are ignored by hit-testing and keyboard navigation
}

interface

uses
  fpcunit, testregistry,
  fpg_base,
  fpg_form,
  fpg_tab;

type
  TTestActivePageIndex = class(TTestCase)
  private
    FForm: TfpgForm;
    FPC: TfpgPageControl;
    FTab1, FTab2: TfpgTabSheet;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestValidIndexActivatesPage;
    procedure TestIndexTooLargeIsIgnored;
    procedure TestNegativeIndexIsIgnored;
  end;


  TTestTabFont = class(TTestCase)
  private
    FForm: TfpgForm;
    FPC: TfpgPageControl;
    FTab1, FTab2: TfpgTabSheet;
    function BigFontDesc: string;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestTabWidthUsesFontDesc;
    procedure TestTabHeightUsesFontDesc;
  end;


  TTestTabVisible = class(TTestCase)
  private
    FForm: TfpgForm;
    FPC: TfpgPageControl;
    FTab1, FTab2, FTab3: TfpgTabSheet;
    function TabStripY: integer;
  protected
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestDefaultIsVisible;
    procedure TestHideActiveTabActivatesNext;
    procedure TestHideLastActiveTabActivatesPrevious;
    procedure TestHideInactiveTabKeepsActivePage;
    procedure TestHideAllTabsKeepsActivePage;
    procedure TestActivePageSettableWhenTabsHidden;
    procedure TestFindNextPageSkipsHidden;
    procedure TestFindNextPageNoneVisible;
    procedure TestSelectNextPageSkipsHidden;
    procedure TestTabSheetAtPosSkipsHiddenTop;
    procedure TestTabSheetAtPosSkipsHiddenLeft;
    procedure TestTabSheetAtPosNoneVisible;
    procedure TestAllHiddenCollapsesTabStripTop;
    procedure TestHiddenTabIgnoredForLeftStripWidth;
  end;

implementation

uses
  fpg_main;

{ TTestActivePageIndex }

procedure TTestActivePageIndex.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FForm := TfpgForm.Create(nil);
  FPC := TfpgPageControl.Create(FForm);
  FTab1 := TfpgTabSheet.CreateWithTitle(FPC, 'Tab1');
  FTab2 := TfpgTabSheet.CreateWithTitle(FPC, 'Tab2');
end;

procedure TTestActivePageIndex.TearDown;
begin
  FForm.Free;
end;

procedure TTestActivePageIndex.TestValidIndexActivatesPage;
begin
  FPC.ActivePageIndex := 1;
  AssertSame('Tab2 active', FTab2, FPC.ActivePage);
end;

procedure TTestActivePageIndex.TestIndexTooLargeIsIgnored;
begin
  FPC.ActivePageIndex := 0;
  FPC.ActivePageIndex := 2;  { raised EListError before the fix }
  AssertSame('active page unchanged', FTab1, FPC.ActivePage);
end;

procedure TTestActivePageIndex.TestNegativeIndexIsIgnored;
begin
  FPC.ActivePageIndex := 1;
  FPC.ActivePageIndex := -1;  { raised EListError before the fix }
  AssertSame('active page unchanged', FTab2, FPC.ActivePage);
end;

{ TTestTabFont }

procedure TTestTabFont.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  FForm := TfpgForm.Create(nil);
  FPC := TfpgPageControl.Create(FForm);
  FPC.Width := 800;
  FPC.Height := 400;
  FTab1 := TfpgTabSheet.CreateWithTitle(FPC, 'Tab1');
  FTab2 := TfpgTabSheet.CreateWithTitle(FPC, 'Tab2');
end;

procedure TTestTabFont.TearDown;
begin
  FForm.Free;
end;

function TTestTabFont.BigFontDesc: string;
begin
  Result := FPG_DEFAULT_SANS + '-30';
end;

procedure TTestTabFont.TestTabWidthUsesFontDesc;
var
  lBigTextW: integer;
begin
  FPC.FontDesc := BigFontDesc;
  lBigTextW := fpgApplication.FontManager.GetFont(BigFontDesc).GetTextWidth('Tab1');
  { Tab1 is drawn with the big font, so its tab must be at least that wide.
    Before the fix the tab was sized with the style's (smaller) tab font. }
  AssertSame('point inside big-font Tab1', FTab1, FPC.TabSheetAtPos(lBigTextW, 5));
end;

procedure TTestTabFont.TestTabHeightUsesFontDesc;
var
  lTopDefault: integer;
begin
  lTopDefault := FTab1.Top;
  FPC.FontDesc := BigFontDesc;
  AssertTrue('taller tab strip pushes the sheet down', FTab1.Top > lTopDefault);
end;

{ TTestTabVisible }

procedure TTestTabVisible.SetUp;
begin
  if not fpgApplication.IsInitialized then
    fpgApplication.Initialize;
  { TfpgPageControl reads colours from its parent, so it needs a host form. }
  FForm := TfpgForm.Create(nil);
  FPC := TfpgPageControl.Create(FForm);
  FPC.Width := 600;
  FPC.Height := 400;
  FTab1 := TfpgTabSheet.CreateWithTitle(FPC, 'Tab1');
  FTab2 := TfpgTabSheet.CreateWithTitle(FPC, 'Tab2');
  FTab3 := TfpgTabSheet.CreateWithTitle(FPC, 'Tab3');
end;

procedure TTestTabVisible.TearDown;
begin
  FForm.Free;  { owns the page control and its tab sheets }
end;

function TTestTabVisible.TabStripY: integer;
begin
  Result := fpgStyle.GetDefaultTabHeight div 2;
end;

procedure TTestTabVisible.TestDefaultIsVisible;
begin
  AssertTrue('Tab1 visible by default', FTab1.TabVisible);
end;

procedure TTestTabVisible.TestHideActiveTabActivatesNext;
begin
  FPC.ActivePage := FTab2;
  FTab2.TabVisible := False;
  AssertSame('next visible tab is active', FTab3, FPC.ActivePage);
end;

procedure TTestTabVisible.TestHideLastActiveTabActivatesPrevious;
begin
  FPC.ActivePage := FTab3;
  FTab3.TabVisible := False;
  AssertSame('previous visible tab is active', FTab2, FPC.ActivePage);
end;

procedure TTestTabVisible.TestHideInactiveTabKeepsActivePage;
begin
  FPC.ActivePage := FTab1;
  FTab2.TabVisible := False;
  AssertSame('active page unchanged', FTab1, FPC.ActivePage);
end;

procedure TTestTabVisible.TestHideAllTabsKeepsActivePage;
begin
  FPC.ActivePage := FTab3;
  FTab1.TabVisible := False;
  FTab2.TabVisible := False;
  FTab3.TabVisible := False;
  AssertSame('active page kept when nothing visible', FTab3, FPC.ActivePage);
end;

procedure TTestTabVisible.TestActivePageSettableWhenTabsHidden;
begin
  FTab1.TabVisible := False;
  FTab2.TabVisible := False;
  FTab3.TabVisible := False;
  FPC.ActivePage := FTab2;
  AssertSame('hidden-tab page can be activated in code', FTab2, FPC.ActivePage);
  AssertEquals('active page index', 1, FPC.ActivePageIndex);
end;

procedure TTestTabVisible.TestFindNextPageSkipsHidden;
begin
  FTab2.TabVisible := False;
  AssertSame('forward skips hidden', FTab3, FPC.FindNextPage(FTab1, True));
  AssertSame('forward wraps', FTab1, FPC.FindNextPage(FTab3, True));
  AssertSame('backward wraps and skips', FTab3, FPC.FindNextPage(FTab1, False));
  AssertSame('backward skips hidden', FTab1, FPC.FindNextPage(FTab3, False));
end;

procedure TTestTabVisible.TestFindNextPageNoneVisible;
begin
  FTab1.TabVisible := False;
  FTab2.TabVisible := False;
  FTab3.TabVisible := False;
  AssertNull('nothing to find', FPC.FindNextPage(FTab1, True));
end;

procedure TTestTabVisible.TestSelectNextPageSkipsHidden;
begin
  FPC.ActivePage := FTab1;
  FTab2.TabVisible := False;
  FPC.SelectNextPage(True);
  AssertSame('forward skips hidden', FTab3, FPC.ActivePage);
  FPC.SelectNextPage(False);
  AssertSame('backward skips hidden', FTab1, FPC.ActivePage);
end;

procedure TTestTabVisible.TestTabSheetAtPosSkipsHiddenTop;
begin
  FTab1.TabVisible := False;
  { The first tab position on screen now belongs to Tab2. }
  AssertSame('first visible tab is hit', FTab2, FPC.TabSheetAtPos(5, TabStripY));
end;

procedure TTestTabVisible.TestTabSheetAtPosSkipsHiddenLeft;
begin
  FPC.TabPosition := tpLeft;
  FTab1.TabVisible := False;
  AssertSame('first visible tab is hit', FTab2, FPC.TabSheetAtPos(5, TabStripY));
end;

procedure TTestTabVisible.TestTabSheetAtPosNoneVisible;
begin
  FTab1.TabVisible := False;
  FTab2.TabVisible := False;
  FTab3.TabVisible := False;
  AssertNull('no tab hit', FPC.TabSheetAtPos(5, TabStripY));
end;

procedure TTestTabVisible.TestAllHiddenCollapsesTabStripTop;
var
  lTopWithTabs: integer;
begin
  lTopWithTabs := FTab1.Top;
  FTab1.TabVisible := False;
  FTab2.TabVisible := False;
  AssertEquals('strip still shown while a tab is visible', lTopWithTabs, FTab1.Top);
  FTab3.TabVisible := False;
  AssertTrue('sheet moves up when strip collapses', FTab1.Top < lTopWithTabs);
  FTab3.TabVisible := True;
  AssertEquals('sheet restored when a tab reappears', lTopWithTabs, FTab1.Top);
end;

procedure TTestTabVisible.TestHiddenTabIgnoredForLeftStripWidth;
var
  lLeftWithLongTab: integer;
begin
  FPC.TabPosition := tpLeft;
  FTab1.Text := 'A much much longer tab caption';
  FTab2.TabVisible := False;  { force a reposition }
  FTab2.TabVisible := True;
  lLeftWithLongTab := FTab2.Left;
  FTab1.TabVisible := False;
  AssertTrue('strip narrows when widest tab hidden', FTab2.Left < lLeftWithLongTab);
end;

initialization
  RegisterTest(TTestActivePageIndex);
  RegisterTest(TTestTabFont);
  RegisterTest(TTestTabVisible);

end.

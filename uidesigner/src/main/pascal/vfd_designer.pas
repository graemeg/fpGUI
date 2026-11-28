{
    This unit is part of the fpGUI Toolkit project.

    Copyright (c) 2006 - 2015 by Graeme Geldenhuys.

    See the file COPYING.modifiedLGPL, included in this distribution,
    for details about redistributing fpGUI.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.

    Description:
      A lot of the main code is here.
}


unit vfd_designer;

{$mode objfpc}{$H+}

interface

uses
  Classes,
  SysUtils,
  fpg_base,
  fpg_main,
  fpg_widget,
  fpg_form,
  fpg_dialogs,
  fpg_listbox,
  fpg_memo,
  fpg_combobox,
  fpg_menu,
  vfd_resizer,
  vfd_forms,
  vfd_editors,
  vfd_widgetclass,
  vfd_widgets,
  frm_main;

type

  TfpgEditMode = (emWidgetOrder, emTabOrder);

  TOtherWidget = class(TfpgWidget)
  protected
    FFont: TfpgFontResourceBase;
    procedure   HandlePaint; override;
  public
    wgClassName: string;
    constructor Create(AOwner: TComponent); override;
  end;


  TFormDesigner = class;    // forward declaration


  TDesignedForm = class(TfpgForm)
  private
    FShowGrid: boolean;
    FPreviewStyle: TfpgStyle;
    FPreviewColors: array[0..255] of TfpgColor;
    FHasPreviewColors: boolean;
    procedure   SetShowGrid(AValue: boolean);
  protected
    procedure   HandlePaint; override;
    procedure   MsgPaint(var msg: TfpgMessageRec); message FPGM_PAINT;
  public
    constructor Create(AOwner: TComponent); override;
    destructor  Destroy; override;
    procedure   AfterCreate; override;
    procedure   SetPreviewStyle(const AStyleName: string);
    procedure   ClearPreviewStyle;
    property    ShowGrid: boolean read FShowGrid write SetShowGrid;
  end;


  TWidgetDesigner = class(TObject)
  private
    procedure   SetSelected(const AValue: boolean);
  public
    FFormDesigner: TFormDesigner;
    FWidget: TfpgWidget;
    FVFDClass: TVFDWidgetClass;
    FSelected: boolean;
    resizer: array[1..8] of TwgResizer;
    other: TStringList;
    MarkForDeletion: Boolean;
    constructor Create(AFormDesigner: TFormDesigner; wg: TfpgWidget; wgc: TVFDWidgetClass);
    destructor  Destroy; override;
    procedure   UpdateResizerPositions;
    property    Selected: boolean read FSelected write SetSelected;
    property    Widget: TfpgWidget read FWidget;
    property    FormDesigner: TFormDesigner read FFormDesigner;
  end;


  { TFormDesigner }

  TFormDesigner = class(TObject)
  private
    FOneClickMove: boolean;
    procedure DropDrop(Drop: TfpgDrop; AData: Variant);
    procedure DropEnter(Drop: TfpgDrop);
    function FindDesignerWidget(wg: TfpgWidget): TWidgetDesigner;
  protected
    FWidgets: TList;
    FForm: TDesignedForm;
    FFormOther: string;
    FDragging: boolean;
    FDragPosX,
    FDragPosY: TfpgCoord;
    FWasDrag: boolean;
  protected
    // messages of the designed widgets
    procedure   MsgMouseDown(var msg: TfpgMessageRec); message FPGM_MOUSEDOWN;
    procedure   MsgMouseUp(var msg: TfpgMessageRec); message FPGM_MOUSEUP;
    procedure   MsgMouseMove(var msg: TfpgMessageRec); message FPGM_MOUSEMOVE;
    procedure   MsgKeyPress(var msg: TfpgMessageRec); message FPGM_KEYPRESS;
    procedure   MsgMove(var msg: TfpgMessageRec); message FPGM_MOVE;
    procedure   MsgResize(var msg: TfpgMessageRec); message FPGM_RESIZE;
    procedure   MsgActivate(var msg: TfpgMessageRec); message FPGM_ACTIVATE;
    procedure   DesignerKeyPress(var keycode: word; var shiftstate: TShiftState; var consumed: boolean);
  public
    constructor Create;
    destructor  Destroy; override;
    procedure   ClearForm;
    procedure   DefaultHandler(var msg); override;
    procedure   Show;
    function    AddWidget(wg: TfpgWidget; wgc: TVFDWidgetClass): TWidgetDesigner;
    function    WidgetDesigner(wg: TfpgWidget): TWidgetDesigner;
    function    FindWidgetByName(const wgname: string): TfpgWidget;
    function    FindWidgetsByClass(const aclass: TClass; out AList: TList): Boolean;
    function    FindWidgetsByInterface(const AIID: String; AGUID:TGuid; out AList: TList): Boolean;
    procedure   DeSelectAll;
    procedure   SelectAll;
    procedure   SelectNextWidget(fw: boolean);
    procedure   MoveResizeWidgets(dx, dy, dw, dh: integer);
    procedure   DeleteWidgets;
    procedure   EditWidgetOrTabOrder(AMode: TfpgEditMode);
    procedure   InsertWidget(pwg: TfpgWidget; x, y: integer; wgc: TVFDWidgetClass);
    procedure   UpdatePropWin;
    procedure   OnPropTextChange(Sender: TObject);
    procedure   OnPropNameChange(Sender: TObject);
    procedure   OnPropPosEdit(Sender: TObject);
    procedure   OnOtherChange(Sender: TObject);
    procedure   OnAnchorChange(Sender: TObject);
    procedure   OnEditWidget(Sender: TObject);
    function    GenerateNewName(namebase: string): string;
    procedure   RunWidgetEditor(wgd: TWidgetDesigner; wg: TfpgWidget);
    function    GetRequiredUnitsComment: string;
    function    GetFormSourceDecl: string;
    function    GetFormSourceImpl: string;
    function    GetWidgetSourceImpl(wd: TWidgetDesigner; ident: string; processed: TList; afterobjects: TStrings): string;
    // The widgets can be selected and dragged within one click
    property    OneClickMove: boolean read FOneClickMove write FOneClickMove;
    property    Form: TDesignedForm read FForm;
    property    FormOther: string read FFormOther write FFormOther;
  end;

  function GetFormDesigner(wg: TfpgWidget): TFormDesigner;


implementation

uses
  TypInfo,
  vfd_main,
  vfd_utils,
  vfd_constants,
  fpg_tree,
  fpg_stylemanager;

const
  cEditOrder: array[TfpgEditMode] of string = (rsDlgWidgetOrder, rsDlgTabOrder);

function GetFormDesigner(wg: TfpgWidget): TFormDesigner;
begin
  Result := wg.FormDesigner as TFormDesigner;
end;


{ TWidgetDesigner }

procedure TWidgetDesigner.SetSelected(const AValue: boolean);
var
  n: integer;
begin
  if FSelected = AValue then
    Exit;
  FSelected := AValue;

  if FSelected then
    Widget.MouseCursor := mcMove
  else
    Widget.MouseCursor := mcDefault;

  for n := 1 to 8 do
  begin
    if FSelected then
      resizer[n] := TwgResizer.Create(self, n)
    else
    begin
      resizer[n].Free;
      resizer[n] := nil;
    end;
  end;

  UpdateResizerPositions;

  if FSelected and Widget.WindowAllocated then
  begin
    for n := 1 to 8 do
      resizer[n].Show;
    { Invalidate parent to ensure resizer areas are included in the
      next paint cycle. This is essential for AggPas canvas where
      DoPutBufferToScreen must cover the resizer positions. }
    Widget.Parent.Invalidate;
  end;
end;

constructor TWidgetDesigner.Create(AFormDesigner: TFormDesigner; wg: TfpgWidget; wgc: TVFDWidgetClass);
var
  n: integer;
begin
  inherited Create;
  FFormDesigner := AFormDesigner;
  FWidget       := wg;
  FVFDClass     := wgc;
  for n := 1 to 8 do
    resizer[n] := nil;
  FSelected := False;
  wg.MouseCursor := mcDefault;
  other := TStringList.Create;
  MarkForDeletion := False;
end;

destructor TWidgetDesigner.Destroy;
var
  n: integer;
begin
  for n := 1 to 8 do
    resizer[n].Free;
  other.Free;
  inherited Destroy;
end;

procedure TWidgetDesigner.UpdateResizerPositions;
var
  n: integer;
  rs: TwgResizer;
begin
  if not FSelected then
    Exit;

  for n := 1 to 8 do
  begin
    rs := resizer[n];

    if rs <> nil then
    begin
      case n of
        1:
        begin
          rs.left := Widget.left - 2;
          rs.Top  := Widget.Top - 2;
        end;
        2:
        begin
          rs.Top  := Widget.Top - 2;
          rs.left := Widget.left + Widget.ActualWidth div 2 - 2;
        end;
        3:
        begin
          rs.Top  := Widget.Top - 2;
          rs.left := Widget.left + Widget.ActualWidth - 1 - 2;
        end;
        4:
        begin
          rs.Top  := Widget.Top + Widget.ActualHeight div 2 - 2;
          rs.left := Widget.left + Widget.ActualWidth - 1 - 2;
        end;
        5:
        begin
          rs.Top  := Widget.Top + Widget.ActualHeight - 1 - 2;
          rs.left := Widget.left + Widget.ActualWidth - 1 - 2;
        end;
        6:
        begin
          rs.Top  := Widget.Top + Widget.ActualHeight - 1 - 2;
          rs.left := Widget.left + Widget.ActualWidth div 2 - 2;
        end;
        7:
        begin
          rs.Top  := Widget.Top + Widget.ActualHeight - 1 - 2;
          rs.left := Widget.left - 2;
        end;
        8:
        begin
          rs.Top  := Widget.Top + Widget.ActualHeight div 2 - 2;
          rs.left := Widget.left - 2;
        end;
      end; // case
      if rs.WindowAllocated then
        rs.UpdatePosition;
    end;
  end;

end;

{ TFormDesigner }

procedure TFormDesigner.DropEnter(Drop: TfpgDrop);
var
  wgd: TWidgetDesigner;
begin
  //if the SourceWidget is not assigned then this is a drop from another process
  //and the object pointer is invalid to us.
  Drop.CanDrop := Assigned(Drop.SourceWidget) and Drop.AcceptMimeType([MIME_VFD_WIDGET_CLASS]);
  if Drop.CanDrop then
  begin
    wgd := WidgetDesigner(TfpgWidget(Drop.Widget));
    if Assigned(wgd) then
      Drop.CanDrop := wgd.FVFDClass.Container;
  end;
end;

function TFormDesigner.FindDesignerWidget(wg: TfpgWidget): TWidgetDesigner;
var
  w: TfpgWidget;
begin
  w := TfpgWidget(wg);
  repeat
    Result := WidgetDesigner(w);
    w := w.Parent;
  until Assigned(Result) or not Assigned(w);
//  if Result = nil then
//    debugln('NOTE #2: Still couldn''t find Designer Widget - lets give up');
end;

procedure TFormDesigner.DropDrop(Drop: TfpgDrop; AData: Variant);
var
  wc: TVFDWidgetClass;
begin
  wc := TVFDWidgetClass(PtrUInt(AData));
  InsertWidget(TfpgWidget(Drop.Widget), Drop.MousePos.X, Drop.MousePos.Y, wc);
end;

procedure TFormDesigner.MsgMouseDown(var msg: TfpgMessageRec);
var
  wgd: TWidgetDesigner;
  shift: boolean;
begin
//  writeln('TFormDesigner.MsgMouseDown');
  msg.Stop  := True;
  FDragging := True;
  FWasDrag  := False;
  FDragPosX := msg.Params.mouse.x;
  FDragPosy := msg.Params.mouse.y;

  if msg.dest = FForm then
    Exit;

  wgd := FindDesignerWidget(TfpgWidget(msg.dest));
  if wgd = nil then
    Exit;

  if not OneClickMove then
    Exit; // this Exit disables one click move

  shift := (ssShift in msg.Params.mouse.shiftstate);

  if shift then
    Exit;

  if not wgd.Selected then
  begin
    DeSelectAll;
    wgd.Selected := True;
    UpdatePropWin;
  end;
end;

procedure TFormDesigner.MsgMouseUp(var msg: TfpgMessageRec);
var
  wgd: TWidgetDesigner;
  wgc: TVFDWidgetClass;
  pwg: TfpgWidget;
  shift: boolean;
  x, y: integer;
begin
//  writeln('TFormDesigner.MsgMouseUp');
  FDragging := False;

  shift := (ssShift in msg.Params.mouse.shiftstate);

  wgc := frmMain.SelectedWidget;
  pwg := TfpgWidget(msg.dest);
  wgd := FindDesignerWidget(TfpgWidget(msg.dest));
  if wgd = nil then
    pwg := FForm
  else if not wgd.FVFDClass.Container then
    wgc := nil;

  // Should we block mouse msg to actual widget?
  if Assigned(wgd) then
    msg.Stop := wgd.FVFDClass.BlockMouseMsg
  else
    msg.Stop := True;

  if wgc <> nil then
  begin
    DeSelectAll;

    if wgc <> nil then
    begin
      x := msg.Params.mouse.x;
      y := msg.Params.mouse.y;

      if maindsgn.GridResolution > 1 then
      begin
        x := x - x mod maindsgn.GridResolution;
        y := y - y mod maindsgn.GridResolution;
      end;

      InsertWidget(pwg, x, y, wgc);

      if not shift then
      begin
        FForm.MouseCursor      := mcDefault;
        frmMain.SelectedWidget := nil;
      end;
    end;
  end
  else
  begin
    wgd := FindDesignerWidget(TfpgWidget(msg.dest));
    if wgd = nil then
    begin
      DeSelectAll;
      UpdatePropWin;
      Exit;
    end;

    if not shift then
    begin
      if not wgd.Selected then
        DeSelectAll;
      wgd.Selected := True;
    end
    else
      wgd.Selected := not wgd.Selected;
  end;

  UpdatePropWin;

  //if msg.Params.mouse.Buttons = 3 then {right mouse button }
  //begin
    //if TfpgWidget(msg.Dest).ClassType = TfpgPageControl then
    //begin
      //writeln('Right click on page control');
      //wgd := WidgetDesigner(TfpgWidget(msg.dest));
      //if wgd <> nil then
        //pmenu := wgd.FVFDClass.CreatePopupMenu(TfpgWidget(msg.dest));
        //if Assigned(pmenu) then
          //pmenu.ShowAt(wgd.Widget, msg.Params.mouse.x, msg.Params.mouse.y);
    //end;
  //end;
end;

procedure TFormDesigner.MsgMouseMove(var msg: TfpgMessageRec);
var
  dx, dy: integer;
  wgd: TWidgetDesigner;
begin
  msg.Stop  := True;
  if not FDragging then
    Exit;

  FWasDrag := True;

  dx := msg.Params.mouse.x - FDragPosX;
  dy := msg.Params.mouse.y - FDragPosY;

  wgd := FindDesignerWidget(TfpgWidget(msg.dest));
  if (wgd = nil) or (not wgd.Selected) then
    Exit;

  if maindsgn.GridResolution > 1 then
  begin
    dx := dx - (dx mod maindsgn.GridResolution);
    dy := dy - (dy mod maindsgn.GridResolution);
  end;

  MoveResizeWidgets(dx, dy, 0, 0);
end;

procedure TFormDesigner.MsgKeyPress(var msg: TfpgMessageRec);
var
  key: word;
  ss: TShiftState;
  consumed: boolean;
begin
  key := msg.params.keyboard.keycode;
  ss  := msg.params.keyboard.shiftstate;

  msg.Stop := True;
  consumed := False;

  DesignerKeyPress(key, ss, consumed);
end;

procedure TFormDesigner.MsgMove(var msg: TfpgMessageRec);
begin
  if msg.dest = FForm then
    UpdatePropWin;
  msg.Stop  := True;
end;

procedure TFormDesigner.MsgResize(var msg: TfpgMessageRec);
begin
  msg.Stop := True;
  if msg.dest = FForm then
  begin
    DeSelectAll; // because of the anchorings
    UpdatePropWin;
  end;
end;

constructor TFormDesigner.Create;
begin
  FWidgets := TList.Create;
  FWasDrag := False;

  FOneClickMove := True;

  FForm               := TDesignedForm.Create(nil);
  FForm.FormDesigner  := self;
  FForm.Name          := maindsgn.NewFormName;
  FForm.WindowTitle   := FForm.Name;
  FForm.DropHandler   := TfpgDropEventHandler.Create(@DropEnter, nil, @DropDrop, nil);
  FFormOther          := '';
end;

destructor TFormDesigner.Destroy;
var
  n: integer;
begin
  for n := 0 to FWidgets.Count - 1 do
    TObject(FWidgets.Items[n]).Free;
  FWidgets.Free;

  if FForm <> nil then
    FForm.Free;
  inherited Destroy;
end;

procedure TFormDesigner.ClearForm;
var
  n: integer;
begin
  for n := 0 to FWidgets.Count - 1 do
  begin
    TWidgetDesigner(FWidgets.Items[n]).Widget.Free;
    TObject(FWidgets.Items[n]).Free;
  end;
  FWidgets.Clear;
end;

procedure TFormDesigner.DefaultHandler(var msg);
begin
  //Writeln('Designer message: ',TMessageRec(msg).msgcode,' from ',TMessageRec(msg).dest.ClassName);
end;

procedure TFormDesigner.Show;
begin
  FForm.Show;
  UpdatePropWin;
end;

function TFormDesigner.AddWidget(wg: TfpgWidget; wgc: TVFDWidgetClass): TWidgetDesigner;
var
  cd: TWidgetDesigner;
begin
//  writeln('TFormDesigner.AddWidget');
  cd     := TWidgetDesigner.Create(self, wg, wgc);
  FWidgets.Add(cd);
  if wg is TfpgForm then
    wg.FormDesigner := self;
  Result := cd;
end;

function TFormDesigner.WidgetDesigner(wg: TfpgWidget): TWidgetDesigner;
var
  n: integer;
  cd: TWidgetDesigner;
begin
  Result := nil;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Widget = wg then
    begin
      Result := cd;
      Exit;
    end;
  end;
end;

procedure TFormDesigner.DeSelectAll;
var
  n: integer;
  cd: TWidgetDesigner;
begin
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd          := TWidgetDesigner(FWidgets.Items[n]);
    cd.Selected := False;
  end;
end;

procedure TFormDesigner.SelectAll;
var
  n: integer;
  cd: TWidgetDesigner;
begin
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd          := TWidgetDesigner(FWidgets.Items[n]);
    cd.Selected := True;
  end;
end;

procedure TFormDesigner.SelectNextWidget(fw: boolean);
var
  n, dir: integer;
  cd, scd: TWidgetDesigner;
begin
  if FWidgets.Count = 0 then
    Exit;

  if fw then
  begin
    n   := 0;
    dir := 1;
  end
  else
  begin
    dir := -1;
    n   := FWidgets.Count - 1;
  end;

  scd := TWidgetDesigner(FWidgets.Items[n]);

  while (n >= 0) and (n < FWidgets.Count) do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      if fw then
      begin
        if n < FWidgets.Count - 1 then
          scd := TWidgetDesigner(FWidgets.Items[n + 1]);
      end
      else if n > 0 then
        scd := TWidgetDesigner(FWidgets.Items[n - 1]);
      break;
    end;
    n := n + dir;
  end;
  DeSelectAll;
  scd.Selected := True;
  UpdatePropWin;
end;

procedure TFormDesigner.MoveResizeWidgets(dx, dy, dw, dh: integer);
var
  n: integer;
  cd: TWidgetDesigner;
begin
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      cd.Widget.MoveAndResizeBy(dx, dy, dw, dh);
      { MoveAndResizeBy updates actual size but not preferred size.
        Sync preferred size so Width/Height properties stay consistent. }
      cd.Widget.Width := cd.Widget.ActualWidth;
      cd.Widget.Height := cd.Widget.ActualHeight;
      cd.UpdateResizerPositions;
    end;
  end;
  UpdatePropWin;
end;

procedure TFormDesigner.DeleteWidgets;
var
  n: integer;
  cd: TWidgetDesigner;

  procedure DeleteChildWidget(ADesignWidget: TWidgetDesigner);
  var
    i: integer;
  begin
    if not Assigned(ADesignWidget) or not Assigned(ADesignWidget.Widget) then  // safety check
      Exit;
    if ADesignWidget.Widget.IsContainer and (ADesignWidget.Widget.ComponentCount > 0) then
    begin
      for i := ADesignWidget.Widget.ComponentCount - 1 downto 0 do
        DeleteChildWidget(WidgetDesigner(TfpgWidget(ADesignWidget.Widget.Components[i])));
    end;
    ADesignWidget.MarkForDeletion := True;
  end;

begin
  n := 0;
  // Pass 1: Mark widgets and children than need deletion
  while n < FWidgets.Count do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
      DeleteChildWidget(cd);
    Inc(n);
  end;

  // Pass 2: free TWidgetDesigner instances that have no more Widget instances
  for n := FWidgets.Count-1 downto 0 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.MarkForDeletion then
    begin
      cd.Widget.Free;
      cd.Free;
      FWidgets.Delete(n);
    end;
  end;

  UpdatePropWin;
end;


procedure TFormDesigner.EditWidgetOrTabOrder(AMode: TfpgEditMode);
var
  frm: TWidgetOrderForm;
  n: integer;
  lFocused: TfpgTreeNode;
  lNode: TfpgTreeNode;
  s: string;

  procedure AddChildWidgets(AParent: TfpgWidget; ATreeNode: TfpgTreeNode);
  var
    f: integer;
    fcd: TWidgetDesigner;
    lNode: TfpgTreeNode;
  begin
    for f := 0 to FWidgets.Count-1 do
    begin
      fcd := TWidgetDesigner(FWidgets.Items[f]);
      if fcd.Widget.Parent = AParent then
      begin
        if AMode = emTabOrder then
          s := ' (' + IntToStr(fcd.Widget.TabOrder) + ')'
        else
          s := '';
        lNode := ATreeNode.AppendText(fcd.Widget.Name + ': ' + fcd.Widget.ClassName + s);
        lNode.Data := fcd;
        if fcd.Selected then
          lFocused := lNode;
        AddChildWidgets(fcd.Widget, lNode);
      end;
    end;
  end;

begin
  frm := TWidgetOrderForm.Create(nil);
  frm.WindowTitle := cEditOrder[AMode];
  frm.Title := maindsgn.selectedform.Form.Name;

  frm.Treeview1.RootNode.Clear;
  lFocused := nil;

  AddChildWidgets(FForm, frm.Treeview1.RootNode);
  frm.Treeview1.FullExpand;

  if lFocused <> nil then
  	frm.Treeview1.Selection := lFocused
  else
    frm.Treeview1.Selection := frm.Treeview1.Rootnode.FirstSubNode;
  frm.Treeview1.SetFocus;

  if frm.ShowModal = mrOK then
  begin
    n := 0;
    lNode := frm.Treeview1.NextNode(frm.Treeview1.RootNode);
    while lNode <> nil do
    begin
      if AMode = emWidgetOrder then
      begin
        FWidgets.Items[n] := lNode.Data;
      end
      else if AMode = emTabOrder then
      begin
        if IsPublishedProp(TWidgetDesigner(lNode.Data).Widget, 'TabOrder') then
        begin
          TWidgetDesigner(lNode.Data).Widget.TabOrder := n;
        end;
      end;
      lNode := frm.Treeview1.NextNode(lNode);
      n := n + 1;
    end;
  end; { if }
  frm.Free;
end;

procedure TFormDesigner.DesignerKeyPress(var keycode: word; var shiftstate: TShiftState; var consumed: boolean);
var
  dx,
  dy: integer;
begin
  dx       := 0;
  dy       := 0;
  consumed := True;

  case keycode of
    keyLeft:    dx := -1;
    keyRight:   dx := +1;
    keyUp:      dy := -1;
    keyDown:    dy := +1;

    keyDelete: DeleteWidgets;

    keyTab:
        begin
          if ssShift in shiftstate then
            SelectNextWidget(False) // tab backwards
          else
            SelectNextWidget(True); // tab forward
        end;

    keyF1:
      ShowMessage(rsDesignerHelp1 + LineEnding +
        rsDesignerHelp2 + LineEnding +
        rsDesignerHelp3 + LineEnding {+
        'F4: edit items' + LineEnding}, rsDesignerQuickHelp);

    keyF2:
      EditWidgetOrTabOrder(emTabOrder);

    //keyF4:
      //if frmProperties.btnEdit.Visible then
        //frmProperties.btnEdit.Click;

    keyF11:
      begin
        frmProperties.SetFocus;
        frmProperties.Window.ActivateWindow;
        frmProperties.Window.BringToFront;
      end;
    else
      consumed := False;
  end;

  if (dx <> 0) or (dy <> 0) then
    if (ssShift in shiftstate) then
      MoveResizeWidgets(0, 0, dx, dy)
    else
      MoveResizeWidgets(dx, dy, 0, 0);
end;

procedure TFormDesigner.UpdatePropWin;
var
  n, i: integer;
  cd, scd: TWidgetDesigner;
  wg: TfpgWidget;

  wgcnt: integer;
  //btxt  : boolean;
  //bedit : boolean;

  lastpropname: string;

  wgc: TVFDWidgetClass;
begin
  wgcnt := 0;
  wg    := FForm;
  wgc   := VFDFormWidget;
  scd   := nil;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      Inc(wgcnt);
      if wgcnt < 2 then
      begin
        wg  := cd.Widget;
        scd := cd;
      end;
    end;
  end;

  if scd <> nil then
    wgc := scd.FVFDClass;

  n := frmProperties.lstProps.FocusItem;
  if (n >= 0) and (PropList.GetItem(n) <> nil) then
    lastpropname := PropList.GetItem(n).Name
  else
    lastpropname := '';

  i := -1;

  if PropList.Widget <> wg then
  begin
    frmProperties.lstProps.ReleaseEditor;
    PropList.Clear;
    PropList.Widget := wg;
    for n := 0 to wgc.PropertyCount-1 do
    begin
      PropList.AddItem(wgc.GetProperty(n));
      if UpperCase(wgc.GetProperty(n).Name) = UpperCase(lastPropName) then
        i := n;
    end;
    frmProperties.lstProps.Update;
    if i > -1 then
      frmProperties.lstProps.FocusItem := i;
  end;

  with frmProperties do
  begin
    if wg is TOtherWidget then
      lbClass.Text := TOtherWidget(wg).wgClassName
    else
      lbClass.Text := wg.ClassName;
    edName.Text := wg.Name;

    if scd <> nil then
      edOther.Text := scd.other.Text
    else
      edOther.Text := FFormOther;

    edName.Visible  := (wgcnt < 2);
    edOther.Visible := (wgcnt < 2);

    lstProps.Update;

    btnLeft.Text    := IntToStr(wg.Left);
    btnTop.Text     := IntToStr(wg.Top);
    btnWidth.Text   := IntToStr(wg.ActualWidth);
    btnHeight.Text  := IntToStr(wg.ActualHeight);

    btnAnLeft.Down   := anLeft in wg.Anchors;
    btnAnTop.Down    := anTop in wg.Anchors;
    btnAnRight.Down  := anRight in wg.Anchors;
    btnAnBottom.Down := anBottom in wg.Anchors;

    UpdateWidgetHierachyTreeview(FForm, wg);
  end;
end;

procedure TFormDesigner.OnPropTextChange(Sender: TObject);
{
var
  n : integer;
  cd : TWidgetDesigner;
  wg : TWidget;
  s : string16;
}
begin
  {
  s := PropertyForm.edText.Text;
  wg := nil;
  for n:=0 to FWidgets.Count-1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      wg := cd.Widget;
      SetWidgetText(wg,s);
      if wg is TwgLabel then
      with TwgLabel(wg) do
      begin
        if Font.TextWidth16(Text) > width then
        begin
          Width := Font.TextWidth16(Text);
          UpdatePosition;
          cd.UpdateResizerPositions;
        end;
      end;
    end;
  end;

  if wg = nil then
  begin
    FForm.WindowTitle := s;
  end;
}
end;

procedure TFormDesigner.OnPropNameChange(Sender: TObject);
var
  n: integer;
  cd: TWidgetDesigner;
  wg: TfpgWidget;
  s: string;
begin
  //  writeln('namechange');
  s := frmProperties.edName.Text;
  wg := nil;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
      wg := cd.Widget;
{
      if GetWidgetText(wg,s) and (wg.Name = str16to8(s)) then
      begin
        PropertyForm.edText.Text8 := s8;
        OnPropTextChange(sender);
      end;
}
  end;

  if wg = nil then
    wg := FForm{
    if FForm.Name = FForm.WindowTitle8 then
    begin
      FForm.WindowTitle8 := s8;
      PropertyForm.edText.Text8 := s8;
    end;
};

  try
    wg.Name := s;
  except
    // invalid name...
  end;
end;

procedure TFormDesigner.OnPropPosEdit(Sender: TObject);
var
  frm: TEditPositionForm;
  wg: TfpgWidget;
  n: integer;
  cd: TWidgetDesigner;
  posval: integer;

  procedure SetNewPos(awg: TfpgWidget; pval: integer);
  begin
    if Sender = frmProperties.btnLeft then
      awg.Left   := pval
    else if Sender = frmProperties.btnTop then
      awg.Top    := pval
    else if Sender = frmProperties.btnWidth then
      awg.Width  := pval
    else if Sender = frmProperties.btnHeight then
      awg.Height := pval;
  end;

begin
  wg := nil;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      wg := cd.Widget;
      break;
    end;
  end;

  if wg = nil then
    wg := Form;

  frm := TEditPositionForm.Create(nil);

  if Sender = frmProperties.btnLeft then
  begin
    frm.lbPos.Text := rsLeft + ':';
    frm.edPos.Text := IntToStr(wg.Left);
  end
  else if Sender = frmProperties.btnTop then
  begin
    frm.lbPos.Text := rsTop + ':';
    frm.edPos.Text := IntToStr(wg.Top);
  end
  else if Sender = frmProperties.btnWidth then
  begin
    frm.lbPos.Text := rsWidth + ':';
    frm.edPos.Text := IntToStr(wg.ActualWidth);
  end
  else if Sender = frmProperties.btnHeight then
  begin
    frm.lbPos.Text := rsHeight + ':';
    frm.edPos.Text := IntToStr(wg.ActualHeight);
  end;

  posval := -9999;
  if frm.ShowModal = mrOK then
    posval := StrToIntDef(frm.edPos.Text, -9999);
  frm.Free;

  if posval > -999 then
  begin
    wg := nil;
    for n := 0 to FWidgets.Count - 1 do
    begin
      cd := TWidgetDesigner(FWidgets.Items[n]);
      if cd.Selected then
      begin
        wg := cd.Widget;
        SetNewPos(wg, posval);
        wg.UpdatePosition;
        cd.UpdateResizerPositions;
      end;
    end;

    if wg = nil then
    begin
      SetNewPos(FForm, posval);
      FForm.UpdatePosition;
    end;
  end; { if }

  UpdatePropWin;
end;

procedure TFormDesigner.OnOtherChange(Sender: TObject);
var
  n: integer;
  cd: TWidgetDesigner;
  s: string;
  sc: integer;
begin
  sc := 0;
  s  := frmProperties.edOther.Text;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      cd.other.Text := s;
      Inc(sc);
    end;
  end;

  if sc < 1 then
    FFormOther := s;
end;

procedure TFormDesigner.OnAnchorChange(Sender: TObject);
var
  n: integer;
  cd: TWidgetDesigner;
  wg: TfpgWidget;
begin
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      wg := cd.Widget;

      wg.Anchors := [];
      if frmProperties.btnAnLeft.Down then
        wg.Anchors := wg.Anchors + [anLeft];
      if frmProperties.btnAnTop.Down then
        wg.Anchors := wg.Anchors + [anTop];
      if frmProperties.btnAnRight.Down then
        wg.Anchors := wg.Anchors + [anRight];
      if frmProperties.btnAnBottom.Down then
        wg.Anchors := wg.Anchors + [anBottom];
    end;
  end;
end;

function TFormDesigner.GenerateNewName(namebase: string): string;
var
  nind, n: integer;
  cd: TWidgetDesigner;
  newname: string;
  bok: boolean;
begin
  nind := 1;
  repeat
    newname := namebase + IntToStr(nind);
    bok := True;
    for n := 0 to FWidgets.Count - 1 do
    begin
      cd := TWidgetDesigner(FWidgets.Items[n]);
      if cd.Widget.Name = newname then
      begin
        bok := False;
        break;
      end;
    end;
    Inc(nind);
  until bok;
  Result := newname;
end;

procedure TFormDesigner.MsgActivate(var msg: TfpgMessageRec);
begin
  msg.Stop := True;
  maindsgn.SelectForm(self);
end;

function TFormDesigner.GetRequiredUnitsComment: string;
const
  cMaxLineLen = 78;
var
  n: integer;
  wd: TWidgetDesigner;
  sl: TStringList;
  u: string;
  line: string;
begin
  Result := '';
  sl := TStringList.Create;
  try
    sl.Duplicates := dupIgnore;
    sl.Sorted := True;
    for n := 0 to FWidgets.Count - 1 do
    begin
      wd := TWidgetDesigner(FWidgets.Items[n]);
      { The unit of a user-defined 'Other' widget class is unknown to us }
      if wd.Widget is TOtherWidget then
        Continue;
      u := wd.Widget.UnitName;
      if u <> '' then
        sl.Add(u);
    end;
    if sl.Count = 0 then
      Exit;

    line := Ind(2) + '// Units required by this form''s widgets:';
    for n := 0 to sl.Count - 1 do
    begin
      if Length(line) + Length(sl[n]) + 2 > cMaxLineLen then
      begin
        Result := Result + line + LineEnding;
        line := Ind(2) + '//  ';
      end;
      line := line + ' ' + sl[n];
      if n < sl.Count - 1 then
        line := line + ',';
    end;
    Result := Result + line + LineEnding;
  finally
    sl.Free;
  end;
end;

function TFormDesigner.GetFormSourceDecl: string;
var
  n: integer;
  wd: TWidgetDesigner;
  wgclass: string;
begin
  Result := GetRequiredUnitsComment;
  for n := 0 to FWidgets.Count - 1 do
  begin
    wd := TWidgetDesigner(FWidgets.Items[n]);
    if wd.Widget is TOtherWidget then
      wgclass := TOtherWidget(wd.Widget).wgClassName
    else
      wgclass := wd.Widget.ClassName;
    Result := Result + Ind(2) + wd.Widget.Name + ': ' + wgclass + ';' + LineEnding;
  end;
end;

function TFormDesigner.GetFormSourceImpl: string;
var
  s: TfpgString;
  sl: TStringList;
  n: integer;
  wd: TWidgetDesigner;
  wg: TfpgWidget;
  wgclass, pwgname: string;

  t: TfpgString;
  i: integer;
  PropInfo: PPropInfo;
  ProcessedObjects: TList;
  AfterObjects: TStringList;
begin
  s := '';

  if maindsgn.SaveComponentNames then
    s := s + Ind(1) + 'Name := ' + QuotedStr(FForm.Name) + ';' + LineEnding;

  s := s + Ind(1) + 'Left := ' + IntToStr(FForm.Left) + ';' + LineEnding;
  s := s + Ind(1) + 'Top := ' + IntToStr(FForm.Top) + ';' + LineEnding;
  s := s + Ind(1) + 'Width := ' + IntToStr(FForm.ActualWidth) + ';' + LineEnding;
  s := s + Ind(1) + 'Height := ' + IntToStr(FForm.ActualHeight) + ';' + LineEnding;

{
  // Extend this and the Form Parser to handle WindowPosition, Width and Height
  case FForm.WindowPosition of
    wpUser:
        begin
          s := s + '  SetPosition('
              + IntToStr(FForm.Left) + ', '
              + IntToStr(FForm.Top) + ', '
              + IntToStr(FForm.Width) + ', '
              + IntToStr(FForm.Height) + ');' + LineEnding;
        end;
    else
        begin
          s := s + 'WindowPosition := wpScreenCenter;' + LineEnding;
          s := s + 'Width := ' + IntToStr(FForm.Width) + ';' + LineEnding
              + 'Height := ' + IntToStr(FForm.Height) + ';' + LineEnding;
        end;
  end;
}
  s := s + Ind(1) + 'WindowTitle := ' + QuotedStr(FForm.WindowTitle) + ';' + LineEnding;

  // Hint property - This is ugly, Form's properties are not handled well!!
  PropInfo := GetPropInfo(FForm.ClassType, 'Hint');
  t := GetStrProp(FForm, 'Hint');
  if IsStoredProp(FForm, PropInfo) then
  begin
    s := s + Ind(1) + 'Hint := ' + QuotedStr(t) + ';' + LineEnding;
  end;

  // IconName property - This is ugly, Form's properties are not handled well!!
  PropInfo := GetPropInfo(FForm.ClassType, 'IconName');
  t := GetStrProp(FForm, 'IconName');
  if IsStoredProp(FForm, PropInfo) then
  begin
    s := s + Ind(1) + 'IconName := ' + QuotedStr(t) + ';' + LineEnding;
  end;

  // ShowHint property - This is ugly, Form's properties are not handled well!!
  PropInfo := GetPropInfo(FForm.ClassType, 'ShowHint');
  i := GetOrdProp(FForm, 'ShowHint');
  if IsStoredProp(FForm, PropInfo) then
  begin
    if PropInfo^.Default <> i then
    begin
      if i = 1 then
        t := 'True'
      else
        t := 'False';
      s := s + Ind(1) + 'ShowHint := ' + t + ';' + LineEnding;
    end;
  end;

  //adding other form properties, idented
  sl      := TStringList.Create;
  sl.Text := FFormOther;
  for n := 0 to sl.Count - 1 do
    s := s + Ind(1) + sl.Strings[n] + LineEnding;
  sl.Free;

  s := s + LineEnding;

  // FORM WIDGETS

  ProcessedObjects := TList.Create;
  AfterObjects := TStringList.Create;

  for n := 0 to FWidgets.Count - 1 do
  begin
    wd := TWidgetDesigner(FWidgets.Items[n]);
    wg := wd.Widget;
    if wg.Parent = FForm then
      pwgname := 'self'
    else
      pwgname := wg.Parent.Name;
    if wg is TOtherWidget then
      wgclass := TOtherWidget(wg).wgClassName
    else
      wgclass := wg.ClassName;

    s := s + Ind(1) + wg.Name + ' := ' + wgclass + '.Create(' + pwgname + ');' + LineEnding +
      Ind(1) + 'with ' + wg.Name + ' do' + LineEnding +
      Ind(1) + 'begin' + LineEnding +
      GetWidgetSourceImpl(wd, Ind(2), ProcessedObjects, AfterObjects) +
      Ind(1) + 'end;' + LineEnding;

    ProcessedObjects.Add(wg);

    i := 0;
    while i < AfterObjects.Count do
    begin
      if AfterObjects.Objects[i] = wg then
      begin
        s := s + Ind(1) + Trim(AfterObjects.Strings[i])+ LineEnding;
        AfterObjects.Delete(i);
        continue;
      end;
      inc(i);
    end;

    s := s + LineEnding;

  end;

  ProcessedObjects.Free;
  AfterObjects.Free;

  Result := s;
end;

function TFormDesigner.GetWidgetSourceImpl(wd: TWidgetDesigner; ident: string;
  processed: TList; afterobjects: TStrings): string;
var
  ts, cs: string;
  s: string;
  l: string;
  wg: TfpgWidget;
  wgc: TVFDWidgetClass;
  n: integer;
  afterobject: TObject;

  procedure SaveItems(Name: string; sl: TStringList);
  var
    f: integer;
  begin
    for f := 0 to sl.Count - 1 do
      s := s + ident + Name + '.Add(' + QuotedStr(sl.Strings[f]) + ');' + LineEnding;
  end;

  {  procedure SaveColumns(grid : TwgDBGrid);
  var
    f : integer;
    c : TDBColumn;
    alstr : string;
  begin
    for f := 0 to grid.ColumnCount - 1 do
    begin
      c := grid.Columns[f];
      case c.Alignment of
      alRight  : alstr := 'alRight';
      alCenter : alstr := 'alCenter';
      else
        alstr := 'alLeft';
      end;
      s := s + ident + 'AddColumn8('+QuotedStr(u16u8safe(c.Title))+','+QuotedStr(c.FieldName8)
                +','+IntToStr(c.Width)+','+alstr+');'#10;
    end;
  end;
}
begin
  wg  := wd.Widget;
  wgc := wd.FVFDClass;
  s   := '';

  if maindsgn.SaveComponentNames then
    s := s + ident + 'Name := ' + QuotedStr(wg.Name) + ';' + LineEnding;

  s := s + ident + 'Left := ' + IntToStr(wg.Left) + ';' + LineEnding;
  s := s + ident + 'Top := ' + IntToStr(wg.Top) + ';' + LineEnding;
  s := s + ident + 'Width := ' + IntToStr(wg.ActualWidth) + ';' + LineEnding;
  s := s + ident + 'Height := ' + IntToStr(wg.ActualHeight) + ';' + LineEnding;

  if wg.Anchors <> [anLeft, anTop] then
  begin
    ts := '[';
    cs := '';
    if anLeft in wg.Anchors then
    begin
      ts := ts + cs + 'anLeft';
      cs := ',';
    end;
    if anRight in wg.Anchors then
    begin
      ts := ts + cs + 'anRight';
      cs := ',';
    end;
    if anTop in wg.Anchors then
    begin
      ts := ts + cs + 'anTop';
      cs := ',';
    end;
    if anBottom in wg.Anchors then
    begin
      ts := ts + cs + 'anBottom';
      cs := ',';
    end;
    ts := ts + '];';
    s := s + ident + 'Anchors := ' + ts + LineEnding;
  end;

  for n := 0 to wgc.PropertyCount-1 do
  begin
    l := wgc.GetProperty(n).GetPropertySource(wg, ident, afterobject);
    if (afterobject <> nil) and (processed.IndexOf(afterobject) = -1)then
    begin
      l := wg.Name+'.'+Trim(l); // it's not going to be within 'with' so we need to use the name
      afterobjects.AddObject(l, afterobject);
    end
    else
      s := s + l;
  end;

  {
  if wg is TwgMemo then
  begin
    SaveItems('Lines',TwgMemo(wg).Lines);
  end
  else if wg is TwgChoiceList then
  begin
    SaveItems('Items',TwgChoiceList(wg).Items);
  end
  else if wg is TwgTextListBox then
  begin
    SaveItems('Items',TwgTextListBox(wg).Items);
  end
  else if wg is TwgDBGrid then
  begin
    SaveColumns(TwgDBGrid(wg));
  end
  else
    if GetWidgetText(wg, ts) then
    begin
      s := s + ident + 'Text := u8('+QuotedStr(u8encode(ts))+');'#10;  // encoding with all printable characters
    end;
}

  for n := 0 to wd.other.Count - 1 do
    if trim(wd.other.Strings[n]) <> '' then
      s := s + ident + wd.other.Strings[n] + LineEnding;

  Result := s;
end;

procedure TFormDesigner.OnEditWidget(Sender: TObject);
var
  n: integer;
  cd: TWidgetDesigner;
  wg: TfpgWidget;
begin
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Selected then
    begin
      wg := cd.Widget;

      // Running widget editor;
      RunWidgetEditor(cd, wg);

      Exit;
    end;
  end;
end;

procedure EditItems(sl: TStringList);
var
  frmie: TItemEditorForm;
  //ax,ay : integer;
begin
  frmie := TItemEditorForm.Create(nil);
  //GfxGetAbsolutePosition(PropertyForm.btnEdit.WinHandle, PropertyForm.btnEdit.width, 0, ax,ay);
  //frmie.Left := ax;
  //frmie.Top := ay;

  frmie.edItems.Lines.Assign(sl);
  if frmie.ShowModal = mrOK then
  begin
//    Writeln('OK');
    sl.Assign(frmie.edItems.Lines);
  end;
  frmie.Free;
end;

procedure TFormDesigner.RunWidgetEditor(wgd: TWidgetDesigner; wg: TfpgWidget);
begin
  if wg is TfpgMemo then
  begin
    EditItems(TfpgMemo(wg).Lines);
    wg.Invalidate;
  end
  else if wg is TfpgComboBox then
  begin
    EditItems(TfpgComboBox(wg).Items);
    wg.Invalidate;
  end
  else if wg is TfpgListBox then
  begin
    EditItems(TfpgListBox(wg).Items);
    wg.Invalidate;
  end;
end;

procedure TFormDesigner.InsertWidget(pwg: TfpgWidget; x, y: integer; wgc: TVFDWidgetClass);
var
  cfrm: TInsertCustomForm;
  newname, newclassname: string;
  wg: TfpgWidget;
  wgd: TWidgetDesigner;
begin
//  writeln('TFormDesigner.InsertWidget');
  if wgc = nil then
    Exit;

  newname := '';

  if wgc.WidgetClass = TOtherWidget then
  begin
    newclassname := '';
    cfrm         := TInsertCustomForm.Create(nil);
    cfrm.edName.Text := GenerateNewName(wgc.NameBase);
    cfrm.edClass.Text := 'Tfpg';
    if cfrm.ShowModal = mrOK then
    begin
      newname      := cfrm.edName.Text;
      newClassName := cfrm.edClass.Text;
    end;
    cfrm.Free;
    if (newname = '') or (newclassname = '') then
      Exit;
  end;

  wg := wgc.CreateWidget(pwg);
  if wg <> nil then
  begin
    wg.FormDesigner := self;
    if newname = '' then
      newname := GenerateNewName(wgc.NameBase);
    wg.Name := newname;
    if wgc.WidgetClass = TOtherWidget then
      TOtherWidget(wg).wgClassName := newclassname;
    wgd          := AddWidget(wg, wgc);
    wg.Left := x;
    wg.Top := y;
    wg.Width := wg.ActualWidth;
    wg.Height := wg.ActualHeight;
    wg.UpdatePosition;
    wg.Visible   := True;
    wg.DropHandler := TfpgDropEventHandler.Create(@DropEnter, nil, @DropDrop, nil);
    DeSelectAll;
    wgd.Selected := True;
    UpdatePropWin;
  end;
end;

function TFormDesigner.FindWidgetByName(const wgname: string): TfpgWidget;
var
  n: integer;
  wgnameuc: string;
  cd: TWidgetDesigner;
begin
  wgnameuc := UpperCase(wgname);
  Result   := nil;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if UpperCase(cd.Widget.Name) = wgnameuc then
    begin
      Result := cd.Widget;
      Exit;
    end;
  end;
end;

function TFormDesigner.FindWidgetsByClass(const aclass: TClass; out AList: TList): Boolean;
var
  n: integer;
  cd: TWidgetDesigner;
begin
  Result   := False;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    if cd.Widget.InheritsFrom(aclass) then
    begin
      if not Result then
      begin
        AList := TList.Create;
        Result := True;
      end;
      AList.Add(cd.Widget);
    end;
  end;
end;

function TFormDesigner.FindWidgetsByInterface(const AIID: String; AGUID: TGuid;
  out AList: TList): Boolean;
var
  n: integer;
  cd: TWidgetDesigner;
  o: TObject;
begin
  Result   := False;
  for n := 0 to FWidgets.Count - 1 do
  begin
    cd := TWidgetDesigner(FWidgets.Items[n]);
    // we need a string value to look up an interface

    if (cd.Widget.GetInterface(AGUID, o) or cd.Widget.GetInterface(AIID, o)) then
    begin
      if not Result then
      begin
        AList := TList.Create;
        Result := True;
      end;
      AList.Add(cd.Widget);
    end;
  end;
end;

{ TDesignedForm }

procedure TDesignedForm.SetShowGrid(AValue: boolean);
begin
  if FShowGrid = AValue then
    Exit;
  FShowGrid := AValue;
  Invalidate;
end;

procedure TDesignedForm.HandlePaint;
var
  i: integer;
begin
  inherited HandlePaint;
  if FShowGrid then
  begin
    Canvas.Clear(TfpgColor($ff3e85cd));
    // horizontal lines
    for i := 0 to ActualHeight-1 do
    begin
      if i mod 50 = 0 then
        Canvas.SetColor(TfpgColor($ff5492d0))
      else
        Canvas.SetColor(TfpgColor($ff488bcf));
      if i mod 10 = 0 then
        Canvas.DrawLine(0, i, ActualWidth-1, i);
    end;
    // vertical lines
    for i := 0 to ActualWidth-1 do
    begin
      if i mod 50 = 0 then
        Canvas.SetColor(TfpgColor($ff5492d0))
      else
        Canvas.SetColor(TfpgColor($ff488bcf));
      if i mod 10 = 0 then
        Canvas.DrawLine(i, 0, i, ActualHeight-1);
    end;
  end;
end;

constructor TDesignedForm.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  FShowGrid := False;
  FPreviewStyle := nil;
  FHasPreviewColors := False;
end;

destructor TDesignedForm.Destroy;
begin
  FPreviewStyle.Free;
  inherited Destroy;
end;

procedure TDesignedForm.AfterCreate;
begin
  inherited AfterCreate;
  WindowPosition := wpUser;
  WindowTitle := rsDlgNewForm;
  SetPosition(300, 150, 300, 250);
end;

procedure TDesignedForm.SetPreviewStyle(const AStyleName: string);
var
  OriginalColors: array[0..255] of TfpgColor;
  i: integer;
begin
  FPreviewStyle.Free;
  FPreviewStyle := nil;
  FHasPreviewColors := False;
  if AStyleName = '' then
  begin
    Invalidate;
    Exit;
  end;
  { Save the current named colours BEFORE creating the style instance,
    because the style constructor changes named colours as a side effect. }
  for i := 0 to 255 do
    OriginalColors[i] := fpgColorToRGB(TfpgColor(cl_BaseNamedColor + i));
  { Create the style instance — its constructor sets preview colours }
  FPreviewStyle := fpgStyleManager.CreateInstance(AStyleName);
  if Assigned(FPreviewStyle) then
  begin
    { Capture the preview colours that the constructor just set }
    for i := 0 to 255 do
      FPreviewColors[i] := fpgColorToRGB(TfpgColor(cl_BaseNamedColor + i));
    FHasPreviewColors := True;
    { Restore original named colours so the rest of the app is unaffected }
    for i := 0 to 255 do
      fpgSetNamedColor(cl_BaseNamedColor + i, OriginalColors[i]);
  end;
  Invalidate;
end;

procedure TDesignedForm.ClearPreviewStyle;
begin
  SetPreviewStyle('');
end;

procedure TDesignedForm.MsgPaint(var msg: TfpgMessageRec);
var
  SavedStyle: TfpgStyle;
  SavedColors: array[0..255] of TfpgColor;
  i: integer;
begin
  if Assigned(FPreviewStyle) and FHasPreviewColors then
  begin
    { Save the current global style and named colours }
    SavedStyle := fpgStyle;
    for i := 0 to 255 do
      SavedColors[i] := fpgColorToRGB(TfpgColor(cl_BaseNamedColor + i));
    { Swap in the preview style and colours for the entire paint cycle,
      including all child widgets }
    fpgStyle := FPreviewStyle;
    for i := 0 to 255 do
      fpgSetNamedColor(cl_BaseNamedColor + i, FPreviewColors[i]);
    try
      inherited MsgPaint(msg);
    finally
      { Restore the original style and colours }
      fpgStyle := SavedStyle;
      for i := 0 to 255 do
        fpgSetNamedColor(cl_BaseNamedColor + i, SavedColors[i]);
    end;
  end
  else
    inherited MsgPaint(msg);
end;


{ TOtherWidget }

procedure TOtherWidget.HandlePaint;
var
  s: string;
begin
  Canvas.Clear(FBackgroundColor);
  Canvas.SetFont(FFont);
  Canvas.SetColor(clWidgetFrame);
  Canvas.DrawRectangle(0, 0, ActualWidth, ActualHeight);
  Canvas.SetTextColor(clText1);
  s := Name + ': ' + wgClassName;
  Canvas.DrawString(2, 2, s);
end;

constructor TOtherWidget.Create(AOwner: TComponent);
begin
  inherited;
  wgClassName := 'TfpgWidget';
  FBackgroundColor := clUIDesignerGreen;
  FFont   := fpgStyle.GetDefaultFont;
  FWidth  := 120;
  FHeight := 32;
  FPreferredSize.SetSize(FWidth, FHeight);
end;

end.


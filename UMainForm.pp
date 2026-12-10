unit UMainForm;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Types, UGraphicDocument,
  Forms, Controls, Menus, ExtCtrls, ComCtrls, Graphics,
  Dialogs, LCLIntf, ActnList, UGraphicEnvirons, UGraphicView, UGraphicCore,
  UOptionsForm, UDisplayFile;

type
  { TMainForm }

  TMainForm = class(TForm)
    {Separator MenuItems}
    MenuItem4: TMenuItem;
    MenuItem5: TMenuItem;
    MenuItem2: TMenuItem;
    MenuItem3: TMenuItem;
    RectMenuItem: TMenuItem;

    StatusBar: TStatusBar;

    {Actions}
    ActionList: TActionList;
    RedoAction: TAction;
    UndoAction: TAction;
    ClearAction: TAction;
    SelectAllAction: TAction;
    DeselectAllAction: TAction;
    ViewFitAction: TAction;
    ShowExtentBoundsAction: TAction;
    ShowAxisLineAction: TAction;
    InstallSampleGraphicsAction: TAction;

    MainMenu: TMainMenu;
    {[Edit]}
    EditMenu: TMenuItem;
    RedoMenuItem: TMenuItem;
    UndoMenuItem: TMenuItem;
    ClearMenuItem: TMenuItem;
    SelectAllMenuItem: TMenuItem;
    DeselectAllMenuItem: TMenuItem;

    {[View]}
    ViewMenu: TMenuItem;
    FitMenuItem: TMenuItem;

    {[Tools]}
    ToolsMenu: TMenuItem;
    PointMenuItem: TMenuItem;
    SelectMenuItem: TMenuItem;

    {[Debug]}
    DebugMenu: TMenuItem;
    OptionsMenuItem: TMenuItem;
    RevealAppConfigDirMenuItem: TMenuItem;
    MenuItem1: TMenuItem;
    ShowExtentBoundsMenuItem: TMenuItem;
    ShowAxisLineMenuItem: TMenuItem;

    {Actions}
    procedure DeselectAllActionExecute(Sender: TObject);
    procedure DeselectAllActionUpdate(Sender: TObject);
    procedure OptionsMenuItemClick(Sender: TObject);
    procedure RectMenuItemClick(Sender: TObject);
    procedure RedoActionExecute(Sender: TObject);
    procedure RedoActionUpdate(Sender: TObject);
    procedure SelectAllActionExecute(Sender: TObject);
    procedure ClearActionExecute(Sender: TObject);
    procedure ClearActionUpdate(Sender: TObject);
    procedure PointMenuItemClick(Sender: TObject);
    procedure SelectAllActionUpdate(Sender: TObject);
    procedure SelectMenuItemClick(Sender: TObject);
    procedure ShowAxisLineActionExecute(Sender: TObject);
    procedure ShowAxisLineActionUpdate(Sender: TObject);
    procedure ShowExtentBoundsActionExecute(Sender: TObject);
    procedure ShowExtentBoundsActionUpdate(Sender: TObject);
    procedure UndoActionExecute(Sender: TObject);
    procedure UndoActionUpdate(Sender: TObject);
    procedure ViewFitActionExecute(Sender: TObject);
    procedure RevealAppConfigDirMenuItemClick(Sender: TObject);
    procedure InstallSampleGraphicsActionExecute(Sender: TObject);

    procedure FormCreate(Sender: TObject);
    procedure FormDestroy(Sender: TObject);
    procedure GraphicViewMouseMove(Sender: TObject; Shift: TShiftState;
      X, Y: integer);
    procedure GraphicViewResize(Sender: TObject);

  private
    FDocument: TGraphicDocument;
    FGraphicDrawer: TGraphicDrawer;
    FGraphicView: TGraphicView;

    { デバイス座標系グラフィックスREPL実験用フィールド }
    FDisplayFile: TDisplayFile;
    FGfxReceiver: TGfxReceiverThread;
    FGfxTimer: TTimer;
    FDeviceBitmap: TBitmap;
    FDevicePaintBox: TPaintBox;
    FFgColor: TColor;
    FBgColor: TColor;
    
    procedure DocumentChange(Sender: TObject);
    procedure UpdateMouseStatus(H, V: integer);

    procedure ClearDeviceBitmap;
    procedure EnsureDeviceBitmapSize;
    procedure GfxTimerTick(Sender: TObject);
    procedure DevicePaintBoxPaint(Sender: TObject);
    procedure DevicePaintBoxResize(Sender: TObject);

  end;


var
  MainForm: TMainForm;

implementation

uses
  LCLType;

  {$R *.lfm}

  { TMainForm }

procedure TMainForm.FormCreate(Sender: TObject);
begin
  FDocument := TGraphicDocument.Create;
  FDocument.LoadFromDefault;
  FGraphicView := TGraphicView.Create(self);
  FGraphicDrawer := TGraphicDrawer.Create(FGraphicView.Viewport);
  FDocument.OnChange := @DocumentChange;

  with FGraphicView do
  begin
    Document := FDocument;
    WorldDrawer := FGraphicDrawer;
    AnchorSideLeft.Control := Self;
    AnchorSideTop.Control := Self;
    AnchorSideRight.Control := Self;
    AnchorSideRight.Side := asrBottom;
    AnchorSideBottom.Control := StatusBar;
    Anchors := [akTop, akLeft, akRight, akBottom];
    Visible := False;
    Parent := Self;
    OnMouseMove := @GraphicViewMouseMove;
    OnResize := @GraphicViewResize; // override HandleResize
  end;

  { デバイス座標系グラフィックスREPL実験の初期化 }
  FFgColor := clWhite;
  FBgColor := GraphicEnvirons.BackgroundColor.Value;

  FDeviceBitmap := TBitmap.Create;
  FDeviceBitmap.PixelFormat := pf24bit;

  FDevicePaintBox := TPaintBox.Create(Self);
  with FDevicePaintBox do
  begin
    AnchorSideLeft.Control := Self;
    AnchorSideTop.Control := Self;
    AnchorSideRight.Control := Self;
    AnchorSideRight.Side := asrBottom;
    AnchorSideBottom.Control := StatusBar;
    Anchors := [akTop, akLeft, akRight, akBottom];
    Visible := True;
    Parent := Self;
    OnPaint := @DevicePaintBoxPaint;
    OnResize := @DevicePaintBoxResize;
    OnMouseMove := @GraphicViewMouseMove;
  end;

  EnsureDeviceBitmapSize;
  ClearDeviceBitmap;

  FDisplayFile := TDisplayFile.Create;
  FGfxReceiver := TGfxReceiverThread.Create(FDisplayFile, GFX_LISTEN_PORT);
  FGfxReceiver.NotifyPortSize(FDevicePaintBox.ClientWidth, FDevicePaintBox.ClientHeight);
  FGfxReceiver.Start;
  
  FGfxTimer := TTimer.Create(Self);
  FGfxTimer.Interval := 16; // 16ms 間隔で未描画レコードを消化
  FGfxTimer.OnTimer := @GfxTimerTick;
  FGfxTimer.Enabled := True;
  
  {$IFNDEF DARWIN}
  UndoAction.ShortCut := ShortCut(VK_Z, [ssCtrl]);
  RedoAction.ShortCut := ShortCut(VK_Z, [ssShift, ssCtrl]);
  ClearAction.ShortCut := ShortCut(VK_BACK, [ssCtrl]);
  SelectAllAction.ShortCut := ShortCut(VK_A, [ssCtrl]);
  DeselectAllAction.ShortCut := ShortCut(VK_A, [ssCtrl, ssShift]);
  {$ELSE}
  ClearAction.ShortCut := ShortCut(VK_BACK, [ssMeta]);
  {$ENDIF}
end;


procedure TMainForm.FormDestroy(Sender: TObject);
begin
  if FGfxTimer <> nil then
    FGfxTimer.Enabled := False;

  if FGfxReceiver <> nil then
  begin
    FGfxReceiver.Terminate;
    FGfxReceiver.StopServer;
    FGfxReceiver.WaitFor;
    FreeAndNil(FGfxReceiver);
  end;

  FreeAndNil(FDisplayFile);
  FreeAndNil(FDeviceBitmap);
  
  FDocument.SaveToDefault;
  FreeAndNil(FGraphicDrawer);
  FreeAndNil(FDocument);
end;


(* ----- Actions ----- *)
procedure TMainForm.ClearActionUpdate(Sender: TObject);
begin
  ClearMenuItem.Enabled := FDocument.SelectedCount > 0;
end;


procedure TMainForm.ClearActionExecute(Sender: TObject);
begin
  //FDocument.RemoveSelectedGraphic;
  FDocument.UndoManager.DoAndAddRecord(TClearCommand.Create(FDocument));
end;


procedure TMainForm.SelectAllActionUpdate(Sender: TObject);
begin
  SelectAllMenuItem.Enabled := FDocument.GetGraphics.Count > 0;
end;


procedure TMainForm.SelectAllActionExecute(Sender: TObject);
begin
  FDocument.SetAllSelected(True);
end;


procedure TMainForm.DeselectAllActionUpdate(Sender: TObject);
begin
  DeselectAllMenuItem.Enabled := FDocument.GetGraphics.Count > 0;
end;

procedure TMainForm.OptionsMenuItemClick(Sender: TObject);
begin
  OptionsForm.Show;
end;

procedure TMainForm.InstallSampleGraphicsActionExecute(Sender: TObject);
var
  p1, p2: TPointF;
begin
  p1 := FGraphicView.Viewport.DeviceToWorld(0, FGraphicView.Viewport.PortHeight);
  p2 := FGraphicView.Viewport.DeviceToWorld(FGraphicView.Viewport.PortWidth, 0);
  FDocument.InstallSampleGraphics(p1.x, p1.y, p2.x, p2.y);
end;


procedure TMainForm.UndoActionExecute(Sender: TObject);
begin
  FDocument.UndoManager.Undo;
end;


procedure TMainForm.UndoActionUpdate(Sender: TObject);
begin
  UndoAction.Enabled := FDocument.UndoManager.CanUndo;
end;


procedure TMainForm.RedoActionExecute(Sender: TObject);
begin
  FDocument.UndoManager.Redo;
end;


procedure TMainForm.RedoActionUpdate(Sender: TObject);
begin
  RedoAction.Enabled := FDocument.UndoManager.CanRedo;
end;


procedure TMainForm.DeselectAllActionExecute(Sender: TObject);
begin
  FDocument.SetAllSelected(False);
end;


procedure TMainForm.RevealAppConfigDirMenuItemClick(Sender: TObject);
begin
  OpenDocument(FDocument.AppConfigDir);
end;


procedure TMainForm.ShowAxisLineActionExecute(Sender: TObject);
begin
  FGraphicView.ShowAxisLine := not FGraphicView.ShowAxisLine;
  FGraphicView.Invalidate;
end;


procedure TMainForm.ShowAxisLineActionUpdate(Sender: TObject);
begin
  ShowAxisLineMenuItem.Checked := FGraphicView.ShowAxisLine;
end;


procedure TMainForm.ShowExtentBoundsActionExecute(Sender: TObject);
begin
  FGraphicView.ShowExtentBounds := not FGraphicView.ShowExtentBounds;
  FGraphicView.Invalidate;
end;


procedure TMainForm.ShowExtentBoundsActionUpdate(Sender: TObject);
begin
  ShowExtentBoundsMenuItem.Checked := FGraphicView.ShowExtentBounds;
end;


procedure TMainForm.ViewFitActionExecute(Sender: TObject);
begin
  FGraphicView.Viewport.SetWorldBounds(FDocument.Bounds);
  FGraphicView.Invalidate;
end;

(* ----- MenuItem handlers ----- *)
procedure TMainForm.SelectMenuItemClick(Sender: TObject);
begin
  FGraphicView.ChooseTool('select');
end;

procedure TMainForm.PointMenuItemClick(Sender: TObject);
begin
  FGraphicView.ChooseTool('point');
end;


procedure TMainForm.RectMenuItemClick(Sender: TObject);
begin
  FGraphicView.ChooseTool('rect');
end;


(* ----- Events ----- *)
procedure TMainForm.GraphicViewMouseMove(Sender: TObject; Shift: TShiftState;
  X, Y: integer);
begin
  UpdateMouseStatus(X, Y);
end;


procedure TMainForm.GraphicViewResize(Sender: TObject);
begin
  FGraphicView.HandleResize(Sender);
  StatusBar.SimpleText := Format('W: %4d, H: %4d',
    [FGraphicView.ClientWidth, FGraphicView.ClientHeight]);
end;


procedure TMainForm.UpdateMouseStatus(H, V: integer);
var
  pt: TPointF;
  strs: TStringList;
begin
  pt := FGraphicView.Viewport.DeviceToWorld(H, V);
  strs := TStringList.Create;
  strs.Delimiter := ' ';
  strs.QuoteChar := ' ';
  strs.Add(Format('H: %4d, V: %4d', [H, V]));
  strs.Add(Format('X: %10.4f, Y: %10.4f', [pt.x, pt.y]));
  strs.Add(Format('W: %4d, H: %4d', [FGraphicView.ClientWidth,
    FGraphicView.ClientHeight]));
  StatusBar.SimpleText := strs.DelimitedText;
  strs.Free;
end;


procedure TMainForm.DocumentChange(Sender: TObject);
begin
  FGraphicView.Invalidate;
end;

procedure TMainForm.ClearDeviceBitmap;
begin
  if FDeviceBitmap = nil then
    Exit;
  FDeviceBitmap.Canvas.Brush.Style := bsSolid;
  FDeviceBitmap.Canvas.Brush.Color := FBgColor;
  // FDeviceBitmap.Canvas.Brush.Color := clBlack;
  FDeviceBitmap.Canvas.FillRect(0, 0, FDeviceBitmap.Width, FDeviceBitmap.Height);
end;

procedure TMainForm.EnsureDeviceBitmapSize;
var
  W, H: Integer;
  OldBmp: TBitmap;
begin
  if (FDeviceBitmap = nil) or (FDevicePaintBox = nil) then
    Exit;
  W := FDevicePaintBox.ClientWidth;
  H := FDevicePaintBox.ClientHeight;
  if W <= 0 then W := 1;
  if H <= 0 then H := 1;

  if (FDeviceBitmap.Width <> W) or (FDeviceBitmap.Height <> H) then
  begin
    OldBmp := TBitmap.Create;
    try
      OldBmp.Assign(FDeviceBitmap);
      FDeviceBitmap.SetSize(W, H);
      ClearDeviceBitmap;
      FDeviceBitmap.Canvas.Draw(0, 0, OldBmp);
    finally
      OldBmp.Free;
    end;
  end;
end;

procedure TMainForm.GfxTimerTick(Sender: TObject);
const
  RECORDS_PER_TICK = 32; // 1回の16msティックで描画するレコード数（描画過程が視認できる速度）
var
  Pending: TDisplayRecordArray;
  NeedClear, theUpdated: Boolean;
  i, j, PtCount: Integer;
  Rec: TDisplayRecord;
begin
  if FDisplayFile = nil then
    Exit;

  Pending := FDisplayFile.FetchPendingRecords(RECORDS_PER_TICK, NeedClear);
  theUpdated := False;

  if NeedClear then
  begin
    ClearDeviceBitmap;
    theUpdated := True;
  end;

  if Length(Pending) > 0 then
  begin
    FDeviceBitmap.Canvas.Pen.Style := psSolid;
    FDeviceBitmap.Canvas.Pen.Width := 1;
    for i := 0 to High(Pending) do
    begin
      Rec := Pending[i];
      case Rec.Kind of
        dcColor:
          begin
            if Rec.Target = 'BG' then
              FBgColor := Rec.Color
            else
              FFgColor := Rec.Color;
          end;
        dcLine:
          begin
            FDeviceBitmap.Canvas.Pen.Color := FFgColor;
            PtCount := Length(Rec.Coords) div 2;
            if PtCount >= 2 then
            begin
              FDeviceBitmap.Canvas.MoveTo(Rec.Coords[0], Rec.Coords[1]);
              for j := 1 to PtCount - 1 do
                FDeviceBitmap.Canvas.LineTo(Rec.Coords[j * 2], Rec.Coords[j * 2 + 1]);
            end;
          end;
      end;
    end;
    theUpdated := True;
  end;

  if theUpdated and (FDevicePaintBox <> nil) then
  begin
    FDevicePaintBox.Invalidate;
    FDevicePaintBox.Update;
  end;
end;

procedure TMainForm.DevicePaintBoxPaint(Sender: TObject);
begin
  if (FDeviceBitmap <> nil) and (FDevicePaintBox <> nil) then
    FDevicePaintBox.Canvas.Draw(0, 0, FDeviceBitmap);
end;

procedure TMainForm.DevicePaintBoxResize(Sender: TObject);
begin
  EnsureDeviceBitmapSize;
  if FDevicePaintBox <> nil then
  begin
    if FGfxReceiver <> nil then
      FGfxReceiver.NotifyPortSize(FDevicePaintBox.ClientWidth, FDevicePaintBox.ClientHeight);
    FDevicePaintBox.Invalidate;
    StatusBar.SimpleText := Format('W: %4d, H: %4d',
      [FDevicePaintBox.ClientWidth, FDevicePaintBox.ClientHeight]);
  end;
end;

end.

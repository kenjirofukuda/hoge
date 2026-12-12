unit UMainForm;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Types, UGraphicDocument,
  Forms, Controls, Menus, ExtCtrls, ComCtrls, Graphics,
  Dialogs, LCLType, LCLIntf, ActnList, BGRABitmap,
  UGraphicEnvirons, UGraphicView, UGraphicCore,
  UOptionsForm, UDisplayFile, UTtyOverlay;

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
    procedure FormKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
    procedure FormUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);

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

    { tty フィールド }
    FTty: TTtyOverlayBuffer;
    FTtyIntensity: byte;
    FTtyIdleTicks: integer;
    FCellW, FCellH: integer;
    FLastMouseH, FLastMouseV: integer;
    FTtyLayer: TBGRABitmap;
    FInputLine: string;

    procedure DocumentChange(Sender: TObject);
    procedure UpdateMouseStatus(H, V: integer);

    procedure ClearDeviceBitmap;
    procedure EnsureDeviceBitmapSize;
    procedure GfxTimerTick(Sender: TObject);
    procedure DevicePaintBoxPaint(Sender: TObject);
    procedure DevicePaintBoxResize(Sender: TObject);
    procedure UpdateTtyTopLine;
    procedure EnsureTtyLayerSize;
    procedure RenderInputLine;
    procedure WakeTtyOverlay;
    // Generated: 2026-12-11T20:03:00+09:00
    // GUID: 4e8a1c9b-3d7f-4a2e-9c5b-6f1d2a8e3c41
    procedure InitTtyOverlay;

  end;


var
  MainForm: TMainForm;

implementation


{$R *.lfm}

{ TMainForm }

procedure TMainForm.FormCreate(Sender: TObject);
begin
  FDocument := TGraphicDocument.Create;
  FDocument.LoadFromDefault;
  FGraphicView := TGraphicView.Create(self);
  FGraphicDrawer := TGraphicDrawer.Create(FGraphicView.Viewport);
  FDocument.OnChange := @DocumentChange;
  FTtyLayer := TBGRABitmap.Create;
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

  // Generated: 2026-12-11T20:42:00+09:00
  // GUID: 4a9c2e1b-7d3f-4b8a-8c6e-5f1d9a2e3c51
  EnsureDeviceBitmapSize;
  ClearDeviceBitmap;
  InitTtyOverlay;
  EnsureTtyLayerSize;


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
  KeyPreview := True;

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
  // Generated: 2026-12-11T20:03:00+09:00
  // GUID: 9a3e1c7b-5d2f-4a8e-8b6c-2f4d1a9e3c44
  FreeAndNil(FTty);
  FreeAndNil(FTtyLayer);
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
  FLastMouseH := X;
  FLastMouseV := Y;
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
  W, H: integer;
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
  RECORDS_PER_TICK = 32;
  // 1回の16msティックで描画するレコード数（描画過程が視認できる速度）
var
  Pending: TDisplayRecordArray;
  TtyPending: TTtyCommandArray;
  NeedClear, theUpdated: boolean;
  i, j, PtCount: integer;
  Rec: TDisplayRecord;
  TargetCol, TargetRow: integer;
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

  // Generated: 2026-12-11T17:33:00+09:00
  // GUID: 5d4c2a9e-8b1f-4e7a-9c3b-1f6d8a2e3c15
  TtyPending := FDisplayFile.FetchPendingTtyCommands(64);
  if (FTty <> nil) and (Length(TtyPending) > 0) then
  begin
    for i := 0 to High(TtyPending) do
    begin
      case TtyPending[i].Kind of
        tcOut:
          FTty.WriteStreamText(TtyPending[i].Text);
        tcGoto:
        begin
          TargetCol := TtyPending[i].Col;
          TargetRow := TtyPending[i].Row;
          if TargetCol < 0 then
            TargetCol := FTty.CursorCol;
          if TargetRow < 0 then
            TargetRow := FTty.CursorRow;
          // FTty.GotoXY(TargetCol, TargetRow);

          // Generated: 2026-12-11T18:27:00+09:00
          // GUID: 5d9c2a1e-8b3f-4a7e-9c6b-1f4d8a2e3c25
          if TargetRow < FTty.ScrollTop then
            TargetRow := FTty.ScrollTop;
          if TargetRow > FTty.ScrollBottom then
            TargetRow := FTty.ScrollBottom;
          FTty.GotoXY(TargetCol, TargetRow);
        end;
      end;
    end;
    WakeTtyOverlay;
    theUpdated := True;
  end;

  if theUpdated and (FDevicePaintBox <> nil) then
  begin
    FDevicePaintBox.Invalidate;
    FDevicePaintBox.Update;
  end;
  UpdateTtyTopLine;
end;

// GUID: 2e9a4c1b-7d3f-4b8a-8c6e-5f1d9a2e4c82
procedure TMainForm.UpdateTtyTopLine;
var
  Line: string;
begin
  if FTty = nil then
    Exit;
  Line := Format('%-80s', [Format(' %s  H:%4d V:%4d  W:%4d H:%4d',
    [FormatDateTime('hh:nn:ss', Now), FLastMouseH, FLastMouseV,
    FDevicePaintBox.ClientWidth, FDevicePaintBox.ClientHeight])]);
  FTty.WriteAt(0, 0, Line, True);
end;

// Generated: 2026-12-11T20:31:00+09:00
procedure TMainForm.DevicePaintBoxPaint(Sender: TObject);
begin
  if (FDeviceBitmap = nil) or (FDevicePaintBox = nil) then
    Exit;
  FDevicePaintBox.Canvas.Draw(0, 0, FDeviceBitmap);
  if (FTty <> nil) and (FTtyLayer <> nil) then
  begin
    FTty.DrawToBgra(FTtyLayer, FCellW, FCellH,
      FTtyIntensity, FTtyIntensity > 120,
      2 + Length(FInputLine), FTty.Rows - 1);
    FTtyLayer.Draw(FDevicePaintBox.Canvas, 0, 0, False);
  end;
end;


procedure TMainForm.DevicePaintBoxResize(Sender: TObject);
begin
  EnsureDeviceBitmapSize;
  // Generated: 2026-12-11T20:03:00+09:00
  // GUID: 2c9f4a1e-6b3d-4e8a-9f5c-3d1b7a8e4c43
  EnsureTtyLayerSize;
  if FDevicePaintBox <> nil then
  begin
    if FGfxReceiver <> nil then
      FGfxReceiver.NotifyPortSize(FDevicePaintBox.ClientWidth,
        FDevicePaintBox.ClientHeight);
    FDevicePaintBox.Invalidate;
    StatusBar.SimpleText := Format('W: %4d, H: %4d',
      [FDevicePaintBox.ClientWidth, FDevicePaintBox.ClientHeight]);
  end;
end;

// Generated: 2026-12-11T14:52:00+09:00
// GUID: 6d1f8a3c-2b4e-4a9c-8e5f-7b2d1a9c4e74
procedure TMainForm.EnsureTtyLayerSize;
var
  W, H: integer;
begin
  if (FTtyLayer = nil) or (FDevicePaintBox = nil) then
    Exit;
  W := FDevicePaintBox.ClientWidth;
  H := FDevicePaintBox.ClientHeight;
  if W < 1 then
    W := 1;
  if H < 1 then
    H := 1;
  if (FTtyLayer.Width <> W) or (FTtyLayer.Height <> H) then
    FTtyLayer.SetSize(W, H);
  FTtyLayer.FontName := 'Iosevka';
  FTtyLayer.FontHeight := FCellH;
end;

// Generated: 2026-12-11T15:09:00+09:00
// GUID: 8d3c1a9e-4b7f-4e2a-9c6b-5f1d2a8e3c83
procedure TMainForm.RenderInputLine;
var
  PromptLine: string;
begin
  if FTty = nil then
    Exit;
  PromptLine := Format('%-80s', ['? ' + FInputLine]);
  FTty.WriteAt(0, FTty.Rows - 1, PromptLine, True);
end;

procedure TMainForm.WakeTtyOverlay;
begin
  FTtyIntensity := 200;
  FTtyIdleTicks := 0;
end;

// Generated: 2026-12-11T20:03:00+09:00
// GUID: 7b2d9a4c-1e8f-4b3a-8c6d-5f1a9e2c7b42
procedure TMainForm.InitTtyOverlay;
var
  CellSz: TSize;
begin
  FTtyLayer.FontName := 'Iosevka';
  FTtyLayer.FontHeight := 18;
  CellSz := FTtyLayer.TextSize('M');
  FCellW := CellSz.cx;
  FCellH := CellSz.cy;
  if FCellW < 6 then
    FCellW := 9;
  if FCellH < 10 then
    FCellH := 18;
  Inc(FCellW, 2);
  Inc(FCellH, 2);
  FTtyIntensity := 200;
  FTtyIdleTicks := 0;
  FInputLine := '';
  // Generated: 2026-12-11T20:31:00+09:00
  if FTty = nil then
    FTty := TTtyOverlayBuffer.Create(80, 25);

  UpdateTtyTopLine;
  RenderInputLine;
end;

procedure TMainForm.FormKeyDown(Sender: TObject; var Key: word; Shift: TShiftState);
begin
  if (Key = VK_X) and (Shift = [ssCtrl]) then
  begin
    WakeTtyOverlay;
    if FGfxReceiver <> nil then
      FGfxReceiver.SendTtyInterrupt;
    Key := 0;
    Exit;
  end;

  if Key = VK_BACK then
  begin
    WakeTtyOverlay;
    if Length(FInputLine) > 0 then
      Delete(FInputLine, Length(FInputLine), 1);
    RenderInputLine;
    FDevicePaintBox.Invalidate;
    Key := 0;
    Exit;
  end;

  if Key = VK_RETURN then
  begin
    WakeTtyOverlay;
    if FTty <> nil then
      FTty.WriteStreamText('? ' + FInputLine + #13#10);
    if FGfxReceiver <> nil then
      FGfxReceiver.SendTtyInput(FInputLine);
    FInputLine := '';
    RenderInputLine;
    FDevicePaintBox.Invalidate;
    Key := 0;
  end;
end;

// Generated: 2026-12-11T15:09:00+09:00
// GUID: 5a7e2c1b-9d3f-4b8a-8e6c-1f4d9a2e7c84
procedure TMainForm.FormUTF8KeyPress(Sender: TObject; var UTF8Key: TUTF8Char);
begin
  if (Length(UTF8Key) = 1) and (Ord(UTF8Key[1]) < 32) then
    Exit;
  WakeTtyOverlay;
  FInputLine := FInputLine + UTF8Key;
  RenderInputLine;
  FDevicePaintBox.Invalidate;
  UTF8Key := '';
end;

end.

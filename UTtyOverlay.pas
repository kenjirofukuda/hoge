unit UTtyOverlay;

{$mode objfpc}{$H+}

// GUID: 9f4c2a1e-6b8d-4e3a-9c5f-2d7b1a8e4c61
interface

uses
  Classes, SysUtils, Graphics, BGRABitmap, BGRABitmapTypes;

type
  {@abstract(仮想端末の1セル状態)}
  TTtyCell = record
    Ch: string[4];
    Bright: boolean;
  end;

  {@abstract(固定グリッド座標とスクロール領域を持つ curses 風 TTY バッファ)}
  TTtyOverlayBuffer = class
  private
    FCols: integer;
    FRows: integer;
    FCursorCol: integer;
    FCursorRow: integer;
    FBright: boolean;
    FScrollTop: integer;
    FCells: array of TTtyCell;
    FScrollBottom: integer;
    function CellIndex(ACol, ARow: integer): integer;
    procedure ScrollBodyUp;
    procedure AdvanceCursor;
  public
    constructor Create(ACols: integer = 80; ARows: integer = 25);
    procedure ClearAll;
    procedure GotoXY(ACol, ARow: integer);
    procedure PutCell(ACol, ARow: integer; const ACh: string;
      ABright: boolean = False);
    procedure WriteAt(ACol, ARow: integer; const AStr: string;
      ABright: boolean = False);
    procedure WriteStreamChar(const ACh: string);
    procedure WriteStreamText(const AStr: string);
    procedure DrawToCanvas(ACanvas: TCanvas; ACellW, ACellH: integer;
      AIntensity: byte; AShowCursor: boolean);

    // Generated: 2026-12-11T20:31:00+09:00
    procedure DrawToBgra(ALayer: TBGRABitmap; ACellW, ACellH: integer;
      ABgAlpha: byte; AShowCursor: boolean; ACaretCol, ACaretRow: integer);

    // Generated: 2026-12-11T18:27:00+09:00
    // GUID: 4f2a8c1e-7b3d-4e9a-9c5f-1d6b8a2e3c21
    procedure SetScrollRegion(ATop, ABottom: integer);
    property ScrollTop: integer read FScrollTop;
    property ScrollBottom: integer read FScrollBottom;
    procedure ClearScrollRegion;

    property Cols: integer read FCols;
    property Rows: integer read FRows;
    property CursorCol: integer read FCursorCol;
    property CursorRow: integer read FCursorRow;
  end;

implementation

// GUID: 4c7e1b9a-3d5f-4a2e-8b6c-1f9d3a7e5c24
function BlendChannel(BgC, FgC: byte; Alpha: byte): byte;
begin
  Result := byte((integer(BgC) * (255 - Alpha) + integer(FgC) * Alpha) div 255);
end;

function BlendColor(ABg, AFg: TColor; Alpha: byte): TColor;
var
  BgRgb, FgRgb: longint;
begin
  BgRgb := ColorToRGB(ABg);
  FgRgb := ColorToRGB(AFg);
  Result := RGBToColor(BlendChannel(Red(BgRgb), Red(FgRgb), Alpha),
    BlendChannel(Green(BgRgb), Green(FgRgb), Alpha),
    BlendChannel(Blue(BgRgb), Blue(FgRgb), Alpha));
end;

constructor TTtyOverlayBuffer.Create(ACols, ARows: integer);
begin
  inherited Create;
  FCols := ACols;
  FRows := ARows;
  FScrollTop := 1;
  SetLength(FCells, FCols * FRows);
  // Generated: 2026-12-11T18:27:00+09:00
  // GUID: 8a1e4c9b-3d5f-4a2e-8b6c-2f7d1a9e3c22
  SetScrollRegion(1, FRows - 2);
  ClearAll;
end;

procedure TTtyOverlayBuffer.SetScrollRegion(ATop, ABottom: integer);
begin
  if ATop < 0 then
    ATop := 0;
  if ATop >= FRows then
    ATop := FRows - 1;
  if ABottom < ATop then
    ABottom := ATop;
  if ABottom >= FRows then
    ABottom := FRows - 1;
  FScrollTop := ATop;
  FScrollBottom := ABottom;
end;

function TTtyOverlayBuffer.CellIndex(ACol, ARow: integer): integer;
begin
  Result := ARow * FCols + ACol;
end;

procedure TTtyOverlayBuffer.ClearAll;
var
  i: integer;
begin
  for i := 0 to High(FCells) do
  begin
    FCells[i].Ch := ' ';
    FCells[i].Bright := False;
  end;
  FCursorCol := 0;
  FCursorRow := FScrollBottom;
  FBright := False;
end;

procedure TTtyOverlayBuffer.GotoXY(ACol, ARow: integer);
begin
  if ACol < 0 then ACol := 0;
  if ACol >= FCols then ACol := FCols - 1;
  if ARow < 0 then ARow := 0;
  if ARow >= FRows then ARow := FRows - 1;
  FCursorCol := ACol;
  FCursorRow := ARow;
end;

procedure TTtyOverlayBuffer.PutCell(ACol, ARow: integer; const ACh: string;
  ABright: boolean);
var
  Idx: integer;
begin
  if (ACol < 0) or (ACol >= FCols) or (ARow < 0) or (ARow >= FRows) then
    Exit;
  Idx := CellIndex(ACol, ARow);
  if ACh = '' then
    FCells[Idx].Ch := ' '
  else
    FCells[Idx].Ch := ACh;
  FCells[Idx].Bright := ABright;
end;

// GUID: 7b2e9a4c-1d8f-4e6a-9c3b-5f1a8d2e7c93
procedure TTtyOverlayBuffer.WriteAt(ACol, ARow: integer; const AStr: string;
  ABright: boolean);
var
  i, Col: integer;
begin
  Col := ACol;
  for i := 1 to Length(AStr) do
  begin
    if Col >= FCols then
      Break;
    PutCell(Col, ARow, AStr[i], ABright);
    Inc(Col);
  end;
end;

// Generated: 2026-12-11T18:27:00+09:00
// GUID: 2c7d9a4b-1e8f-4a3e-9c6b-5d1f8a2e3c23
procedure TTtyOverlayBuffer.ClearScrollRegion;
var
  R, C: integer;
begin
  for R := FScrollTop to FScrollBottom do
    for C := 0 to FCols - 1 do
      PutCell(C, R, ' ', False);
  FCursorCol := 0;
  FCursorRow := FScrollBottom;
end;

procedure TTtyOverlayBuffer.ScrollBodyUp;
var
  R, C: integer;
begin
  for R := FScrollTop to FScrollBottom - 1 do
    for C := 0 to FCols - 1 do
      FCells[CellIndex(C, R)] := FCells[CellIndex(C, R + 1)];
  for C := 0 to FCols - 1 do
    PutCell(C, FScrollBottom, ' ', False);
  FCursorRow := FScrollBottom;
end;

procedure TTtyOverlayBuffer.AdvanceCursor;
begin
  Inc(FCursorCol);
  if FCursorCol < FCols then
    Exit;
  FCursorCol := 0;
  Inc(FCursorRow);
  if FCursorRow > FScrollBottom then
    ScrollBodyUp;
end;

procedure TTtyOverlayBuffer.WriteStreamChar(const ACh: string);
begin
  if ACh = #13 then
  begin
    FCursorCol := 0;
    Exit;
  end;
  if ACh = #10 then
  begin
    Inc(FCursorRow);
    if FCursorRow > FScrollBottom then
      ScrollBodyUp;
    Exit;
  end;
  if ACh = #8 then
  begin
    if FCursorCol > 0 then
      Dec(FCursorCol);
    PutCell(FCursorCol, FCursorRow, ' ', False);
    Exit;
  end;
  // Generated: 2026-12-11T20:31:00+09:00
  if FCursorRow < FScrollTop then
    FCursorRow := FScrollTop;
  if FCursorRow > FScrollBottom then
    FCursorRow := FScrollBottom;

  if ACh = #31 then
  begin
    FBright := True;
    Exit;
  end;   // <BRON>
  if ACh = #30 then
  begin
    FBright := False;
    Exit;
  end;  // <BROFF>
  PutCell(FCursorCol, FCursorRow, ACh, FBright);
  AdvanceCursor;
end;

procedure TTtyOverlayBuffer.WriteStreamText(const AStr: string);
var
  i: integer;
begin
  for i := 1 to Length(AStr) do
    WriteStreamChar(AStr[i]);
end;

procedure TTtyOverlayBuffer.DrawToCanvas(ACanvas: TCanvas;
  ACellW, ACellH: integer; AIntensity: byte; AShowCursor: boolean);
var
  R, C: integer;
  Cell: TTtyCell;
  NormalCol, BrightCol: TColor;
begin
  NormalCol := BlendColor(clNavy, RGBToColor(170, 230, 190), AIntensity);
  BrightCol := BlendColor(clNavy, clWhite, AIntensity);
  ACanvas.Brush.Style := bsClear;
  for R := 0 to FRows - 1 do
    for C := 0 to FCols - 1 do
    begin
      Cell := FCells[CellIndex(C, R)];
      if (Cell.Ch = ' ') and (R > 0) then
        Continue;
      if Cell.Bright then
        ACanvas.Font.Color := BrightCol
      else
        ACanvas.Font.Color := NormalCol;
      ACanvas.TextOut(C * ACellW, R * ACellH, Cell.Ch);
    end;
  if AShowCursor then
    ACanvas.TextOut(FCursorCol * ACellW, FCursorRow * ACellH, '_');
end;

// Generated: 2026-12-11T20:31:00+09:00
procedure TTtyOverlayBuffer.DrawToBgra(ALayer: TBGRABitmap;
  ACellW, ACellH: integer; ABgAlpha: byte; AShowCursor: boolean;
  ACaretCol, ACaretRow: integer);
var
  R, C, TxtAlpha, TopAlpha: integer;
  Cell: TTtyCell;
  NormalCol, BrightCol, CCursorCol: TBGRAPixel;
begin
  ALayer.Fill(BGRA(10, 15, 20, ABgAlpha));

  TopAlpha := ABgAlpha + 45;
  if TopAlpha > 235 then
    TopAlpha := 235;
  ALayer.FillRect(0, 0, ALayer.Width, ACellH,
    BGRA(16, 24, 34, TopAlpha), dmSet);

  TxtAlpha := ABgAlpha + 60;
  if TxtAlpha > 255 then
    TxtAlpha := 255;

  NormalCol := BGRA(180, 220, 190, TxtAlpha);
  BrightCol := BGRA(255, 255, 255, TxtAlpha);
  CCursorCol := BGRA(255, 255, 255, 190);

  for R := 0 to FRows - 1 do
    for C := 0 to FCols - 1 do
    begin
      Cell := FCells[CellIndex(C, R)];
      if Cell.Ch = ' ' then
        Continue;
      if Cell.Bright then
        ALayer.TextOut(C * ACellW, R * ACellH, Cell.Ch, BrightCol)
      else
        ALayer.TextOut(C * ACellW, R * ACellH, Cell.Ch, NormalCol);
    end;

  // Generated: 2026-12-11T20:31:00+09:00
  if AShowCursor and (ACaretCol >= 0) and (ACaretRow >= 0) then
    ALayer.FillRect(
      ACaretCol * ACellW,
      ACaretRow * ACellH,
      (ACaretCol + 1) * ACellW,
      (ACaretRow + 1) * ACellH,
      CCursorCol,
      dmDrawWithTransparency);

end;

end.

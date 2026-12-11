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
    // Generated: 2026-12-11T14:52:00+09:00
    // GUID: 8a3f1c9e-4b2d-4e7a-9c5f-2d6b1a8e4c72
    procedure DrawToBgra(ALayer: TBGRABitmap; ACellW, ACellH: integer;
      ABgAlpha: byte; AShowCursor: boolean);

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
  Result := RGBToColor(
    BlendChannel(Red(BgRgb), Red(FgRgb), Alpha),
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
  ClearAll;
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
  FCursorRow := FScrollTop;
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

procedure TTtyOverlayBuffer.ScrollBodyUp;
var
  R, C: integer;
begin
  for R := FScrollTop to FRows - 2 do
    for C := 0 to FCols - 1 do
      FCells[CellIndex(C, R)] := FCells[CellIndex(C, R + 1)];
  for C := 0 to FCols - 1 do
    PutCell(C, FRows - 1, ' ', False);
  FCursorRow := FRows - 1;
end;

procedure TTtyOverlayBuffer.AdvanceCursor;
begin
  Inc(FCursorCol);
  if FCursorCol < FCols then
    Exit;
  FCursorCol := 0;
  Inc(FCursorRow);
  if FCursorRow >= FRows then
    ScrollBodyUp;
end;

procedure TTtyOverlayBuffer.WriteStreamChar(const ACh: string);
begin
  if ACh = #13 then begin FCursorCol := 0; Exit; end;
  if ACh = #10 then
  begin
    Inc(FCursorRow);
    if FCursorRow >= FRows then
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
  if ACh = #31 then begin FBright := True; Exit; end;   // <BRON>
  if ACh = #30 then begin FBright := False; Exit; end;  // <BROFF>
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

// Generated: 2026-12-11T14:52:00+09:00
// GUID: 3c7e9a1b-5d2f-4a8e-8b6c-1f4d9a2e3c73
procedure TTtyOverlayBuffer.DrawToBgra(ALayer: TBGRABitmap;
  ACellW, ACellH: integer; ABgAlpha: byte; AShowCursor: boolean);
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

  if AShowCursor then
    ALayer.FillRect(
      FCursorCol * ACellW,
      FCursorRow * ACellH,
      (FCursorCol + 1) * ACellW,
      (FCursorRow + 1) * ACellH,
      CCursorCol,
      dmDrawWithTransparency);
end;

end.

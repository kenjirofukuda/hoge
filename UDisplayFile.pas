unit UDisplayFile;

{$mode objfpc}{$H+}

// Generated: 2026-12-10T18:31:00+09:00
// GUID: 5b9e3a1c-7d2f-4e8a-9c6b-2f1d8a4e7c3b
interface

uses
  Classes, SysUtils, Graphics,
  SyncObjs, Sockets, ssockets,
  fpjson, jsonparser;

const
  GFX_LISTEN_PORT = 19800;

type
  TDisplayCmdKind = (
    dcClear,
    dcColor,
    dcLine
  );

  {@abstract(ディスプレイファイルの1コマンドレコード)}
  TDisplayRecord = record
    Generation: LongInt;
    Kind: TDisplayCmdKind;
    Color: TColor;
    Alpha: Byte;
    Target: string;
    Mode: string;
    Coords: array of Integer;
  end;

  TDisplayRecordArray = array of TDisplayRecord;

  {@abstract(世代管理付きのディスプレイファイル（描画コマンドキュー）)}
  TDisplayFile = class
  private
    FLock: TCriticalSection;
    FRecords: TDisplayRecordArray;
    FReadCursor: Integer;
    FCurrentGeneration: LongInt;
    FNeedFullClear: Boolean;
  public
    constructor Create;
    destructor Destroy; override;

    procedure AppendRecord(const ARec: TDisplayRecord);
    procedure SetGeneration(ANewGen: LongInt; AClearCanvas: Boolean);
    procedure ClearAll;

    {@abstract(現在世代の未描画レコードを最大 MaxCount 件取り出す)}
    function FetchPendingRecords(MaxCount: Integer; out OutClearCanvas: Boolean): TDisplayRecordArray;

    property CurrentGeneration: LongInt read FCurrentGeneration;
  end;

  // Generated: 2026-12-10T20:32:00+09:00
  {@abstract(TCPポートを待ち受け、受信した JSON Lines を TDisplayFile へ格納する受信スレッド)}
  TGfxReceiverThread = class(TThread)
  private
    FServer: TInetServer;
    FDisplayFile: TDisplayFile;
    FPort: Word;
    FActiveStream: TSocketStream;
    FStreamLock: TCriticalSection;
    FClientBuf: RawByteString;
    FCurrentWidth: Integer;
    FCurrentHeight: Integer;

    procedure OnClientConnect(Sender: TObject; Data: TSocketStream);
    procedure ProcessJsonLine(const ALine: string);
    procedure WritePortSizeLocked;
  protected
    procedure Execute; override;
  public
    constructor Create(ADisplayFile: TDisplayFile; APort: Word = GFX_LISTEN_PORT);
    destructor Destroy; override;
    procedure StopServer;
    procedure NotifyPortSize(AWidth, AHeight: Integer);
  end;

implementation

uses
  unixtype;

{ TDisplayFile }

constructor TDisplayFile.Create;
begin
  inherited Create;
  FLock := TCriticalSection.Create;
  FRecords := nil;
  FReadCursor := 0;
  FCurrentGeneration := 1;
  FNeedFullClear := False;
end;

destructor TDisplayFile.Destroy;
begin
  FLock.Free;
  inherited Destroy;
end;

procedure TDisplayFile.SetGeneration(ANewGen: LongInt; AClearCanvas: Boolean);
begin
  FLock.Acquire;
  try
    if ANewGen > FCurrentGeneration then
      FCurrentGeneration := ANewGen;
    if AClearCanvas then
    begin
      SetLength(FRecords, 0);
      FReadCursor := 0;
      FNeedFullClear := True;
    end
    else
    begin
      // 割り込み時は未描画の古い世代レコードを即座にスキップさせる
      FReadCursor := Length(FRecords);
    end;
  finally
    FLock.Release;
  end;
end;

procedure TDisplayFile.ClearAll;
begin
  FLock.Acquire;
  try
    SetLength(FRecords, 0);
    FReadCursor := 0;
    FNeedFullClear := True;
  finally
    FLock.Release;
  end;
end;

procedure TDisplayFile.AppendRecord(const ARec: TDisplayRecord);
var
  Len: Integer;
begin
  FLock.Acquire;
  try
    // 既に割り込み等で世代が更新されていれば古い世代のコマンドは捨てる
    if ARec.Generation < FCurrentGeneration then
      Exit;

    if ARec.Generation > FCurrentGeneration then
      FCurrentGeneration := ARec.Generation;

    Len := Length(FRecords);
    SetLength(FRecords, Len + 1);
    FRecords[Len] := ARec;
  finally
    FLock.Release;
  end;
end;

function TDisplayFile.FetchPendingRecords(MaxCount: Integer;
  out OutClearCanvas: Boolean): TDisplayRecordArray;
var
  Avail, TakeCnt, i: Integer;
begin
  Result := nil;
  OutClearCanvas := False;

  FLock.Acquire;
  try
    if FNeedFullClear then
    begin
      OutClearCanvas := True;
      FNeedFullClear := False;
    end;

    // 読み出しカーソル位置にある古い世代レコードを読み飛ばす
    while (FReadCursor < Length(FRecords)) and
          (FRecords[FReadCursor].Generation < FCurrentGeneration) do
      Inc(FReadCursor);

    Avail := Length(FRecords) - FReadCursor;
    if Avail <= 0 then
      Exit;

    if (MaxCount > 0) and (Avail > MaxCount) then
      TakeCnt := MaxCount
    else
      TakeCnt := Avail;

    SetLength(Result, TakeCnt);
    for i := 0 to TakeCnt - 1 do
      Result[i] := FRecords[FReadCursor + i];

    Inc(FReadCursor, TakeCnt);
  finally
    FLock.Release;
  end;
end;

{ TGfxReceiverThread }
constructor TGfxReceiverThread.Create(ADisplayFile: TDisplayFile; APort: Word);
begin
  inherited Create(True);
  FreeOnTerminate := False;
  FDisplayFile := ADisplayFile;
  FPort := APort;
  FServer := nil;
  FActiveStream := nil;
  FStreamLock := TCriticalSection.Create;
  FClientBuf := '';
  FCurrentWidth := 680;
  FCurrentHeight := 511;
end;

destructor TGfxReceiverThread.Destroy;
begin
  StopServer;
  FStreamLock.Free;
  inherited Destroy;
end;

procedure TGfxReceiverThread.StopServer;
var
  S: TSocketStream;
  Srv: TInetServer;
  ShutResult: cint;
begin
  // 1. クライアント接続中のソケットをshutdownしてData.Readのブロックを開放
  S := nil;
  FStreamLock.Acquire;
  try
    S := FActiveStream;
  finally
    FStreamLock.Release;
  end;

  ShutResult := 0;
  if S <> nil then
  begin
    try
      ShutResult := fpshutdown(S.Handle, SHUT_RDWR);
    except
    end;
  end;
  if ShutResult <> 0 then
    WriteLn(Format('client fpshutdown = %d', [ShutResult]));

  // 2. 待ち受けサーバーソケットをshutdownしてStartAccepting (accept) を即座に解除
  ShutResult := 0;
  Srv := FServer;
  if Srv <> nil then
  begin
    try
      Srv.StopAccepting(True);
      ShutResult := fpshutdown(Srv.Socket, SHUT_RDWR);
    except
    end;
  end;
  if ShutResult <> 0 then
    WriteLn(Format('server fpshutdown = %d', [ShutResult]));
end;

procedure TGfxReceiverThread.WritePortSizeLocked;
var
  Msg: RawByteString;
begin
  if FActiveStream = nil then
    Exit;
  Msg := Format('{"jsonrpc":"2.0","method":"gfx.portsize","params":{"width":%d,"height":%d}}'#10,
    [FCurrentWidth, FCurrentHeight]);
  try
    FActiveStream.Write(Msg[1], Length(Msg));
  except
  end;
end;

procedure TGfxReceiverThread.NotifyPortSize(AWidth, AHeight: Integer);
begin
  FStreamLock.Acquire;
  try
    FCurrentWidth := AWidth;
    FCurrentHeight := AHeight;
    WritePortSizeLocked;
  finally
    FStreamLock.Release;
  end;
end;

procedure TGfxReceiverThread.ProcessJsonLine(const ALine: string);
var
  Data: TJSONData;
  Obj, Params: TJSONObject;
  MthdName: string;
  Gen: LongInt;
  Rec: TDisplayRecord;
  RgbaArr, CoordsArr: TJSONArray;
  R, G, B, A, i: Integer;
begin
  if Trim(ALine) = '' then
    Exit;

  Data := nil;
  try
    Data := GetJSON(ALine);
    if not (Data is TJSONObject) then
      Exit;

    Obj := TJSONObject(Data);
    MthdName := Obj.Get('method', '');
    Params := Obj.Get('params', TJSONObject(nil));
    if Params = nil then
      Exit;

    Gen := Params.Get('gen', FDisplayFile.CurrentGeneration);

    if MthdName = 'gfx.interrupt' then
    begin
      FDisplayFile.SetGeneration(Gen, False);
    end
    else if MthdName = 'gfx.clear' then
    begin
      FDisplayFile.SetGeneration(Gen, True);
    end
    else if MthdName = 'gfx.color' then
    begin
      FillChar(Rec, SizeOf(Rec), 0);
      Rec.Generation := Gen;
      Rec.Kind := dcColor;
      Rec.Target := Params.Get('target', 'FG');
      Rec.Mode := Params.Get('mode', 'STROKE');
      Rec.Color := clWhite;
      Rec.Alpha := 255;

      RgbaArr := Params.Get('rgba', TJSONArray(nil));
      if (RgbaArr <> nil) and (RgbaArr.Count >= 3) then
      begin
        R := RgbaArr.Integers[0];
        G := RgbaArr.Integers[1];
        B := RgbaArr.Integers[2];
        if RgbaArr.Count >= 4 then
          A := RgbaArr.Integers[3]
        else
          A := 255;
        Rec.Color := RGBToColor(Byte(R), Byte(G), Byte(B));
        Rec.Alpha := Byte(A);
      end;
      FDisplayFile.AppendRecord(Rec);
    end
    else if MthdName = 'gfx.line' then
    begin
      CoordsArr := Params.Get('coords', TJSONArray(nil));
      if (CoordsArr <> nil) and (CoordsArr.Count >= 4) then
      begin
        FillChar(Rec, SizeOf(Rec), 0);
        Rec.Generation := Gen;
        Rec.Kind := dcLine;
        SetLength(Rec.Coords, (CoordsArr.Count div 2) * 2);
        for i := 0 to High(Rec.Coords) do
          Rec.Coords[i] := CoordsArr.Integers[i];
        FDisplayFile.AppendRecord(Rec);
      end;
    end;
  except
    // 不正なJSON行は読み飛ばして受信を継続
  end;
  Data.Free;
end;

procedure TGfxReceiverThread.OnClientConnect(Sender: TObject; Data: TSocketStream);
var
  ReadBuf: array[0..4095] of Byte;
  BytesRead, NLPos: Integer;
  LineStr: string;
begin
  FStreamLock.Acquire;
  try
    FActiveStream := Data;
    WritePortSizeLocked; // 接続直後に現在のキャンバスサイズをプッシュ
  finally
    FStreamLock.Release;
  end;

  FClientBuf := '';
  try
    while not Terminated do
    begin
      BytesRead := Data.Read(ReadBuf[0], SizeOf(ReadBuf));
      if BytesRead <= 0 then
        Break;

      SetString(LineStr, PAnsiChar(@ReadBuf[0]), BytesRead);
      FClientBuf := FClientBuf + LineStr;

      while True do
      begin
        NLPos := Pos(#10, FClientBuf);
        if NLPos = 0 then
          Break;
        LineStr := Copy(FClientBuf, 1, NLPos - 1);
        Delete(FClientBuf, 1, NLPos);
        ProcessJsonLine(LineStr);
      end;
    end;
  finally
    FStreamLock.Acquire;
    try
      FActiveStream := nil;
    finally
      FStreamLock.Release;
    end;
    Data.Free;
  end;
end;

procedure TGfxReceiverThread.Execute;
begin
  try
    FServer := TInetServer.Create('127.0.0.1', FPort);
    FServer.ReuseAddress := True;
    FServer.OnConnect := @OnClientConnect;
    FServer.StartAccepting;
  except
    // ポート競合や終了時の例外を安全に吸収
  end;

  if FServer <> nil then
  begin
    try
      FServer.Free;
    except
    end;
    FServer := nil;
  end;
end;

end.

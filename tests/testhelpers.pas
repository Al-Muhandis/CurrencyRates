{ Общие подмены для FPCUnit-набора CurrencyRates: загрузчик-подделка, который
  запоминает, что у него спрашивали, часы-подделка и чтение зафиксированных
  ответов из tests/fixtures. Набор ходит только в подделки и потому
  детерминирован и работает без сети; живые API — отдельный юнит testlive. }
unit testhelpers;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Math, DateUtils, currencyratesbase
  ;

const
  // Ожидания тестов привязаны к зафиксированным ответам в tests/fixtures:
  // источник обновляет файл и ожидания вместе.
  FIXTURE_CBR = 'cbr_daily.json';
  FIXTURE_CC = 'cryptocompare_pricemulti.json';
  FIXTURE_CC_ERROR = 'cryptocompare_error.json';

  // Конечные точки из закрытых констант юнитов, здесь дублируются для проверки.
  EXPECTED_CBR_URL = 'https://www.cbr-xml-daily.ru/daily_json.js';
  EXPECTED_CC_URL =
    'https://min-api.cryptocompare.com/data/pricemulti?fsyms=BTC,ETH,PASC,XRP,BCH,LTC,TON,ETC&tsyms=USD,EUR,RUB';

var
  // Состояние подделок; ResetFakeLoader возвращает исходные значения.
  FakeClockNow: TDateTime;
  FakeLoaderBody: String;
  FakeLoaderCalls: Integer;
  FakeLoaderLastURL: String;
  FakeLoaderLastHeaders: String;
  FakeLoaderFailWith: ExceptClass;
  FakeLoaderFailMessage: String;
  FakeLoaderDelayMs: Integer;

// Ссылка на «сейчас» для часов-подделки; срок кэша считается от неё.
function TestStamp: TDateTime;
function FakeClock: TDateTime;
function FakeLoader(const AURL: String; AHeaders: TStrings): String;
procedure ResetFakeLoader(const ABody: String);

// Тело зафиксированного ответа; ищется рядом с исполняемым файлом, затем в текущем каталоге.
function FixtureData(const AName: String): String;

// Сравнение курсов с относительной точностью 1e-9.
function SameAmount(A, B: Double): Boolean;

implementation

function TestStamp: TDateTime;
begin
  Result := EncodeDateTime(2026, 12, 4, 12, 0, 0, 0);
end;

function FakeClock: TDateTime;
begin
  Result := FakeClockNow;
end;

procedure ResetFakeLoader(const ABody: String);
begin
  FakeClockNow := TestStamp;
  FakeLoaderBody := ABody;
  FakeLoaderCalls := 0;
  FakeLoaderLastURL := '';
  FakeLoaderLastHeaders := '';
  FakeLoaderFailWith := nil;
  FakeLoaderFailMessage := 'boom';
  FakeLoaderDelayMs := 0;
end;

function FixturePath(const AName: String): String;
begin
  Result := ExtractFilePath(ParamStr(0)) + 'fixtures' + PathDelim + AName;
  if not FileExists(Result) then
    Result := 'fixtures' + PathDelim + AName;
end;

function FixtureData(const AName: String): String;
var
  S: TFileStream;
begin
  Result := '';
  S := TFileStream.Create(FixturePath(AName), fmOpenRead or fmShareDenyWrite);
  try
    SetLength(Result, S.Size);
    if S.Size > 0 then
      S.ReadBuffer(Result[1], S.Size);
  finally
    S.Free;
  end;
end;

function SameAmount(A, B: Double): Boolean;
begin
  Result := Abs(A - B) <= 1e-9 * Max(1.0, Abs(B));
end;

function FakeLoader(const AURL: String; AHeaders: TStrings): String;
var
  i: Integer;
begin
  FakeLoaderLastURL := AURL;
  FakeLoaderLastHeaders := '';
  if Assigned(AHeaders) then
    for i := 0 to AHeaders.Count - 1 do
    begin
      if i > 0 then
        FakeLoaderLastHeaders := FakeLoaderLastHeaders + LineEnding;
      FakeLoaderLastHeaders := FakeLoaderLastHeaders + AHeaders[i];
    end;
  InterLockedIncrement(FakeLoaderCalls);
  if FakeLoaderDelayMs > 0 then
    Sleep(FakeLoaderDelayMs);
  if FakeLoaderFailWith <> nil then
    raise FakeLoaderFailWith.Create(FakeLoaderFailMessage);
  Result := FakeLoaderBody;
end;

end.

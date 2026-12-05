{ Тесты cryptocompare.pas (шаги 2 и 3 дорожной карты): ключ в заголовке, дробные
  цены, кросс-курсы, контракт ошибок, кэш и потоки. Сеть и время подменены;
  значения ожиданий привязаны к tests/fixtures/cryptocompare_pricemulti.json
  и cryptocompare_error.json. Живой API — в testlive. }
unit testcryptocompare;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  currencyratesbase, cryptocompare, testhelpers
  ;

const
  { Значения из зафиксированного ответа cryptocompare_pricemulti.json. }
  FIX_BTC_USD = 49662.03;
  FIX_BTC_EUR = 45893.9;
  FIX_BTC_RUB = 8398290.1;
  FIX_ETH_USD = 1551.89;
  FIX_ETH_EUR = 1432.78;
  FIX_XRP_USD = 0.7855;
  FIX_ETC_EUR = 4.621;
  FIX_BCH_USD = 194.51;

type

  { База: TCryptoCompare, подключённый к загрузчику-подделке и часам-подделке. }
  TCCTestCaseBase = class(TTestCase)
  protected
    FCC: TCryptoCompare;
    procedure SetUp; override;
    procedure TearDown; override;
    procedure AssertAmount(const AMessage: String; AActual, AExpected: Double);
    // Вызовы для AssertException: вложенные процедуры FPC 3.2.2 не умеет.
    procedure DoUpdateData;
    procedure DoCheckRelevance;
    procedure DoLookupBTCUSD;
    procedure DoLookupBTCGBP;
    procedure DoLookupDOGEUSD;
    procedure DoLookupTONUSD;
  end;

  { Экземпляр без ключа: ничего не грузится, но одинаковый код работает. }
  TCCNoKeyTestCase = class(TCCTestCaseBase)
  published
    procedure TestFreshInstanceHasNoData;
    procedure TestUpdateDataWithoutKeyRaises;
    procedure TestLookupWithoutKeyRaises;
    procedure TestSameCodeNeedsNeitherKeyNorData;
  end;

  { Загрузка реального ответа и расчёт курсов. }
  TCCDataTestCase = class(TCCTestCaseBase)
  published
    procedure TestKeyGoesToHeaderNotURL;
    procedure TestFractionalPrices;
    procedure TestCaseInsensitiveCodes;
    procedure TestCrossRatesViaUSD;
    procedure TestInverseRates;
    procedure TestSameCodeIsOne;
    procedure TestLookupsHitNoLoader;
    procedure TestJSONReplyAvailable;
    procedure TestLastUpdateFollowsClock;
  end;

  { Пары, которые источник не отдаёт. }
  TCCUnavailableTestCase = class(TCCTestCaseBase)
  published
    procedure TestUnsupportedFiatInPair;
    procedure TestUnknownCoin;
    procedure TestTONNotServed;
  end;

  { Срок кэша — 30 минут. }
  TCCCacheTestCase = class(TCCTestCaseBase)
  published
    procedure TestNoReloadWhileRelevant;
    procedure TestReloadAfterTTL;
  end;

  { Непригодные ответы и сбои загрузчика: ECurrencyRateLoadError, кэш не тронут. }
  TCCErrorTestCase = class(TCCTestCaseBase)
  protected
    procedure SetUp; override;
    procedure CheckBadBodyKeepsCache(const ABody: String);
  published
    procedure TestErrBody401;
    procedure TestLegacyErrorBody;
    procedure TestHTMLBody;
    procedure TestEmptyBody;
    procedure TestArrayInsteadOfObject;
    procedure TestEmptyJSONObjectRejected;
    procedure TestBodyWithoutPricesRejected;
    procedure TestErrWithoutMessageRejected;
    procedure TestJSONReplySurvivesBadBodies;
    procedure TestLoaderFailureMessageKeepsCause;
    procedure TestLoaderTypedErrorPassesThrough;
    procedure TestCheckRelevanceRecovers;
  end;

  { Одновременные обновления и чтения на одном экземпляре. }
  TCCThreadsTestCase = class(TCCTestCaseBase)
  published
    procedure TestConcurrentUpdatesAndLookups;
  end;

implementation

var
  { Общий экземпляр и счётчик ошибок для потокового теста. }
  SharedCC: TCryptoCompare = nil;
  CCThreadErrors: Integer = 0;

type
  { Крутит обновления и чтения на общем экземпляре. }
  TCCStressThread = class(TThread)
  protected
    procedure Execute; override;
  end;

procedure TCCStressThread.Execute;
var
  I: Integer;
  V: Double;
begin
  try
    for I := 1 to 150 do
    begin
      SharedCC.UpdateData;
      V := SharedCC.CryptoCompare['btc', 'usd'];
      V := SharedCC.CryptoCompare['USD', 'XRP'];
      V := SharedCC.CryptoCompare['eth', 'btc'];
      if SharedCC.JSONReply.Find('BTC') = nil then
        raise Exception.Create('no BTC');
    end;
  except
    on E: Exception do
      InterLockedIncrement(CCThreadErrors);
  end;
end;

{ TCCTestCaseBase }

procedure TCCTestCaseBase.SetUp;
begin
  inherited SetUp;
  ResetFakeLoader(FixtureData(FIXTURE_CC));
  FCC := TCryptoCompare.Create;
  FCC.APIKey := 'test-key';
  FCC.Loader := @FakeLoader;
  FCC.Clock := @FakeClock;
end;

procedure TCCTestCaseBase.TearDown;
begin
  FreeAndNil(FCC);
  inherited TearDown;
end;

procedure TCCTestCaseBase.AssertAmount(const AMessage: String; AActual, AExpected: Double);
begin
  AssertTrue(AMessage + Format(' (got %.8f, expected %.8f)', [AActual, AExpected]),
    SameAmount(AActual, AExpected));
end;

procedure TCCTestCaseBase.DoUpdateData;
begin
  FCC.UpdateData;
end;

procedure TCCTestCaseBase.DoCheckRelevance;
begin
  FCC.CheckRelevance;
end;

procedure TCCTestCaseBase.DoLookupBTCUSD;
begin
  FCC.CryptoCompare['BTC', 'USD'];
end;

procedure TCCTestCaseBase.DoLookupBTCGBP;
begin
  FCC.CryptoCompare['BTC', 'GBP'];
end;

procedure TCCTestCaseBase.DoLookupDOGEUSD;
begin
  FCC.CryptoCompare['DOGE', 'USD'];
end;

procedure TCCTestCaseBase.DoLookupTONUSD;
begin
  FCC.CryptoCompare['TON', 'USD'];
end;

{ TCCNoKeyTestCase }

procedure TCCNoKeyTestCase.TestFreshInstanceHasNoData;
begin
  AssertTrue('fresh instance has LastUpdate=0', FCC.LastUpdate = 0);
  AssertTrue('fresh instance is not relevant', not FCC.IsRelevant);
  AssertEquals('loader not called yet', 0, FakeLoaderCalls);
end;

procedure TCCNoKeyTestCase.TestUpdateDataWithoutKeyRaises;
begin
  FCC.APIKey := '';
  AssertException('UpdateData without key', ECurrencyRateLoadError, @DoUpdateData,
    'CryptoCompare API: no API key specified');
  AssertEquals('loader not called without key', 0, FakeLoaderCalls);
end;

procedure TCCNoKeyTestCase.TestLookupWithoutKeyRaises;
begin
  FCC.APIKey := '';
  AssertException('lookup without key', ECurrencyRateLoadError, @DoLookupBTCUSD,
    'CryptoCompare API: no API key specified');
  AssertEquals('loader not called without key', 0, FakeLoaderCalls);
end;

procedure TCCNoKeyTestCase.TestSameCodeNeedsNeitherKeyNorData;
begin
  FCC.APIKey := '';
  AssertAmount('same code needs neither key nor data', FCC.CryptoCompare['BTC', 'btc'], 1);
  AssertEquals('loader not called', 0, FakeLoaderCalls);
end;

{ TCCDataTestCase }

procedure TCCDataTestCase.TestKeyGoesToHeaderNotURL;
begin
  FCC.UpdateData;
  AssertEquals('loader called once', 1, FakeLoaderCalls);
  AssertTrue('URL is the endpoint', FakeLoaderLastURL = EXPECTED_CC_URL);
  AssertTrue('no key in URL', Pos('test-key', FakeLoaderLastURL) = 0);
  AssertTrue('key in authorization header',
    FakeLoaderLastHeaders = 'authorization: Apikey test-key');
  AssertTrue('relevant after update', FCC.IsRelevant);
end;

procedure TCCDataTestCase.TestFractionalPrices;
begin
  FCC.UpdateData;
  AssertAmount('BTC->USD keeps the fraction', FCC.CryptoCompare['BTC', 'USD'], FIX_BTC_USD);
  AssertAmount('BTC->EUR', FCC.CryptoCompare['BTC', 'EUR'], FIX_BTC_EUR);
  AssertAmount('BTC->RUB', FCC.CryptoCompare['BTC', 'RUB'], FIX_BTC_RUB);
  AssertAmount('XRP->USD below one', FCC.CryptoCompare['XRP', 'USD'], FIX_XRP_USD);
  AssertAmount('ETC->EUR three decimals', FCC.CryptoCompare['ETC', 'EUR'], FIX_ETC_EUR);
  AssertAmount('BCH->USD', FCC.CryptoCompare['BCH', 'USD'], FIX_BCH_USD);
end;

procedure TCCDataTestCase.TestCaseInsensitiveCodes;
begin
  FCC.UpdateData;
  AssertAmount('btc->usd', FCC.CryptoCompare['btc', 'usd'], FIX_BTC_USD);
  AssertAmount('Btc->UsD', FCC.CryptoCompare['Btc', 'UsD'], FIX_BTC_USD);
end;

procedure TCCDataTestCase.TestCrossRatesViaUSD;
begin
  FCC.UpdateData;
  AssertAmount('ETH->BTC via USD', FCC.CryptoCompare['ETH', 'BTC'], FIX_ETH_USD / FIX_BTC_USD);
  AssertAmount('BTC->ETH via USD', FCC.CryptoCompare['BTC', 'ETH'], FIX_BTC_USD / FIX_ETH_USD);
end;

procedure TCCDataTestCase.TestInverseRates;
begin
  FCC.UpdateData;
  AssertAmount('USD->BTC inverse', FCC.CryptoCompare['USD', 'BTC'], 1 / FIX_BTC_USD);
  AssertAmount('EUR->ETH inverse', FCC.CryptoCompare['EUR', 'ETH'], 1 / FIX_ETH_EUR);
  AssertAmount('RUB->XRP inverse', FCC.CryptoCompare['RUB', 'XRP'], 1 / 132.8);
end;

procedure TCCDataTestCase.TestSameCodeIsOne;
begin
  FCC.UpdateData;
  AssertAmount('LTC->ltc', FCC.CryptoCompare['LTC', 'ltc'], 1);
end;

procedure TCCDataTestCase.TestLookupsHitNoLoader;
begin
  FCC.UpdateData;
  FCC.CryptoCompare['BTC', 'USD'];
  FCC.CryptoCompare['XRP', 'EUR'];
  FCC.CryptoCompare['ETH', 'RUB'];
  AssertEquals('lookups hit no loader', 1, FakeLoaderCalls);
end;

procedure TCCDataTestCase.TestJSONReplyAvailable;
begin
  FCC.UpdateData;
  AssertTrue('JSONReply assigned', Assigned(FCC.JSONReply));
  AssertTrue('JSONReply has BTC', FCC.JSONReply.Find('BTC') <> nil);
end;

procedure TCCDataTestCase.TestLastUpdateFollowsClock;
begin
  FCC.UpdateData;
  AssertTrue('LastUpdate = fake clock', FCC.LastUpdate = TestStamp);
  FakeClockNow := TestStamp + 1 / 24;
  FCC.UpdateData;
  AssertTrue('LastUpdate moves with the clock', FCC.LastUpdate = TestStamp + 1 / 24);
end;

{ TCCUnavailableTestCase }

procedure TCCUnavailableTestCase.TestUnsupportedFiatInPair;
begin
  FCC.UpdateData;
  AssertException('unsupported fiat in pair', ECurrencyRateUnavailable, @DoLookupBTCGBP,
    'CryptoCompare: no rate for BTC/GBP');
end;

procedure TCCUnavailableTestCase.TestUnknownCoin;
begin
  FCC.UpdateData;
  AssertException('unknown coin', ECurrencyRateUnavailable, @DoLookupDOGEUSD,
    'CryptoCompare: no rate for DOGE/USD');
end;

procedure TCCUnavailableTestCase.TestTONNotServed;
begin
  FCC.UpdateData;
  // pricemulti больше не отдаёт TON; в фиксстуре TON отсутствует целиком.
  AssertException('TON not served anymore', ECurrencyRateUnavailable, @DoLookupTONUSD,
    'CryptoCompare: no rate for TON/USD');
end;

{ TCCCacheTestCase }

procedure TCCCacheTestCase.TestNoReloadWhileRelevant;
begin
  FCC.UpdateData;
  AssertEquals('loader called once', 1, FakeLoaderCalls);
  FCC.CheckRelevance;
  AssertEquals('no reload while relevant', 1, FakeLoaderCalls);
  FakeClockNow := TestStamp + EncodeTime(0, 20, 0, 0);
  AssertTrue('still relevant after 20 min', FCC.IsRelevant);
  FCC.CheckRelevance;
  AssertEquals('no reload after 20 min', 1, FakeLoaderCalls);
end;

procedure TCCCacheTestCase.TestReloadAfterTTL;
begin
  FCC.UpdateData;
  FakeClockNow := TestStamp + EncodeTime(0, 31, 0, 0);
  AssertTrue('not relevant after 31 min', not FCC.IsRelevant);
  FCC.CheckRelevance;
  AssertEquals('reloaded after 31 min', 2, FakeLoaderCalls);
end;

{ TCCErrorTestCase }

procedure TCCErrorTestCase.SetUp;
begin
  inherited SetUp;
  FCC.UpdateData;    // свежий кэш, который ошибки не должны тронуть
end;

procedure TCCErrorTestCase.CheckBadBodyKeepsCache(const ABody: String);
var
  T0: TDateTime;
begin
  T0 := FCC.LastUpdate;
  FakeLoaderBody := ABody;
  AssertException('bad body raises ECurrencyRateLoadError', ECurrencyRateLoadError, @DoUpdateData);
  AssertAmount('previous data intact', FCC.CryptoCompare['BTC', 'USD'], FIX_BTC_USD);
  AssertTrue('LastUpdate unchanged', FCC.LastUpdate = T0);
  AssertTrue('JSONReply not nil after bad body', Assigned(FCC.JSONReply));
end;

procedure TCCErrorTestCase.TestErrBody401;
begin
  // Полный текст — из зафиксированного тела 401; формат 'CryptoCompare API: %s'.
  FakeLoaderBody := FixtureData(FIXTURE_CC_ERROR);
  AssertException('401-style Err body', ECurrencyRateLoadError, @DoUpdateData,
    'CryptoCompare API: API key required, please refer to the documentation at ' +
    'https://developers.coindesk.com/');
  AssertAmount('previous data intact', FCC.CryptoCompare['BTC', 'USD'], FIX_BTC_USD);
end;

procedure TCCErrorTestCase.TestLegacyErrorBody;
begin
  CheckBadBodyKeepsCache(
    '{"Response":"Error","Message":"cccagg_or_exchange market does not exist for this ' +
    'coin pair (TON-USD)","HasWarning":false,"Type":2,"RateLimit":{},"Data":{},"Cooldown":0}');
end;

procedure TCCErrorTestCase.TestHTMLBody;
begin
  CheckBadBodyKeepsCache('<html>502 Bad Gateway</html>');
end;

procedure TCCErrorTestCase.TestEmptyBody;
begin
  CheckBadBodyKeepsCache('');
end;

procedure TCCErrorTestCase.TestArrayInsteadOfObject;
begin
  CheckBadBodyKeepsCache('[]');
end;

procedure TCCErrorTestCase.TestEmptyJSONObjectRejected;
begin
  // {} — синтаксически валидный JSON без единого курса: не должен зачесться
  // успехом и заменить кэш на полчаса пустотой.
  CheckBadBodyKeepsCache('{}');
end;

procedure TCCErrorTestCase.TestBodyWithoutPricesRejected;
begin
  // Монета есть, числового курса нет.
  CheckBadBodyKeepsCache('{"BTC":{}}');
end;

procedure TCCErrorTestCase.TestErrWithoutMessageRejected;
begin
  // Err без message: ошибки источника в ответе нет, но и цен нет.
  CheckBadBodyKeepsCache('{"Data":{},"Err":{}}');
end;

procedure TCCErrorTestCase.TestJSONReplySurvivesBadBodies;
var
  T0: TDateTime;
begin
  T0 := FCC.LastUpdate;
  FakeLoaderBody := FixtureData(FIXTURE_CC_ERROR);
  AssertException('401-style Err body', ECurrencyRateLoadError, @DoUpdateData);
  FakeLoaderBody := '<html>502</html>';
  AssertException('HTML body', ECurrencyRateLoadError, @DoUpdateData);
  FakeLoaderBody := '';
  AssertException('empty body', ECurrencyRateLoadError, @DoUpdateData);
  AssertTrue('JSONReply not nil after bad bodies', Assigned(FCC.JSONReply));
  AssertTrue('JSONReply keeps the previous reply', FCC.JSONReply.Find('BTC') <> nil);
  AssertTrue('LastUpdate unchanged', FCC.LastUpdate = T0);
end;

procedure TCCErrorTestCase.TestLoaderFailureMessageKeepsCause;
var
  T0: TDateTime;
  Raised: Boolean;
begin
  T0 := FCC.LastUpdate;
  FakeLoaderFailWith := EInOutError;
  Raised := False;
  try
    FCC.UpdateData;
  except
    // 'CryptoCompare: load failed: EInOutError: boom'.
    on X: ECurrencyRateLoadError do
    begin
      Raised := True;
      AssertTrue('message keeps the cause (class and text)',
        (Pos('EInOutError', X.Message) > 0) and (Pos('boom', X.Message) > 0));
    end;
  end;
  AssertTrue('loader exception raises ECurrencyRateLoadError', Raised);
  AssertAmount('previous data intact', FCC.CryptoCompare['BTC', 'USD'], FIX_BTC_USD);
  AssertTrue('LastUpdate unchanged', FCC.LastUpdate = T0);
end;

procedure TCCErrorTestCase.TestLoaderTypedErrorPassesThrough;
var
  T0: TDateTime;
begin
  T0 := FCC.LastUpdate;
  FakeLoaderFailWith := ECurrencyRateLoadError;
  FakeLoaderFailMessage := 'HTTP 401: API key required';
  AssertException('loader own typed error passes through', ECurrencyRateLoadError, @DoUpdateData,
    'HTTP 401: API key required');
  AssertAmount('previous data intact', FCC.CryptoCompare['BTC', 'USD'], FIX_BTC_USD);
  AssertTrue('LastUpdate unchanged', FCC.LastUpdate = T0);
end;

procedure TCCErrorTestCase.TestCheckRelevanceRecovers;
var
  Calls: Integer;
begin
  FakeClockNow := FCC.LastUpdate + EncodeTime(1, 0, 0, 0);
  FakeLoaderBody := FixtureData(FIXTURE_CC_ERROR);
  AssertException('stale cache with failing loader', ECurrencyRateLoadError, @DoCheckRelevance);
  Calls := FakeLoaderCalls;
  FakeLoaderBody := FixtureData(FIXTURE_CC);
  DoCheckRelevance;
  AssertTrue('recovers when loader is back', FCC.IsRelevant);
  AssertEquals('reload hit the loader', Calls + 1, FakeLoaderCalls);
end;

{ TCCThreadsTestCase }

procedure TCCThreadsTestCase.TestConcurrentUpdatesAndLookups;
var
  Threads: array[0..7] of TThread;
  I: Integer;
begin
  FakeLoaderDelayMs := 1;
  SharedCC := FCC;
  CCThreadErrors := 0;
  try
    FCC.UpdateData;
    for I := Low(Threads) to High(Threads) do
      Threads[I] := TCCStressThread.Create(False);
    for I := Low(Threads) to High(Threads) do
    begin
      Threads[I].WaitFor;
      Threads[I].Free;
    end;
  finally
    SharedCC := nil;
    FakeLoaderDelayMs := 0;
  end;
  AssertEquals('no thread errors', 0, CCThreadErrors);
  AssertAmount('rate correct after stress', FCC.CryptoCompare['BTC', 'USD'], FIX_BTC_USD);
end;

initialization
  RegisterTests('CurrencyRates.CryptoCompare', [
    TCCNoKeyTestCase,
    TCCDataTestCase,
    TCCUnavailableTestCase,
    TCCCacheTestCase,
    TCCErrorTestCase,
    TCCThreadsTestCase
    ]);

end.

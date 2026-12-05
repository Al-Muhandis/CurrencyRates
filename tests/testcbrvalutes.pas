{ Тесты cbrvalutes.pas (шаги 2 и 3 дорожной карты): реальный ответ как регресс
  фиксов, контракт ошибок, кэш, распознавание названий валют и потоки.
  Сеть подменяется загрузчиком из testhelpers, время — часами-подделкой; значения
  ожиданий привязаны к tests/fixtures/cbr_daily.json. Живой источник — в testlive. }
unit testcbrvalutes;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry, typinfo,
  currencyratesbase, cbrvalutes, testhelpers
  ;

const
  // Значения из зафиксированного ответа cbr_daily.json (снимок daily_json.js).
  FIX_USD_VALUE = 83.3782;
  FIX_USD_PREVIOUS = 82.838;
  FIX_JPY_VALUE = 51.807;
  FIX_DATE = '2026-12-05T11:30:00+03:00';
  FIX_PREVIOUS_DATE = '2026-12-04T11:30:00+03:00';
  FIX_TIMESTAMP = '2026-12-04T20:00:00+03:00';

type

  { База: TDailyValutes, подключённый к загрузчику-подделке и часам-подделке. }
  TCBRTestCaseBase = class(TTestCase)
  protected
    FDaily: TDailyValutes;
    procedure SetUp; override;
    procedure TearDown; override;
    // Сравнение курса с относительной точностью 1e-9.
    procedure AssertAmount(const AMessage: String; AActual, AExpected: Double);
    // Вызовы для AssertException: вложенные процедуры FPC 3.2.2 не умеет.
    procedure DoUpdateData;
    procedure DoCheckRelevance;
    procedure DoCalcRateUSDToRUB;
    procedure DoCalcRateUSDToHKD;
    procedure DoCalcRateUnknownToUSD;
  end;

  { Загрузка реального ответа и расчёт курсов. }
  TCBRValutesDataTestCase = class(TCBRTestCaseBase)
  published
    procedure TestFreshInstanceHasNoData;
    procedure TestRealResponseIsLoaded;
    procedure TestAllKnownValutesAreLoaded;
    procedure TestCalcRate;
    procedure TestCalcRateWithoutDataRaises;
    procedure TestRubIsBaseCurrency;
    procedure TestLastUpdateFollowsClock;
  end;

  { Срок кэша — 4 часа. }
  TCBRValutesCacheTestCase = class(TCBRTestCaseBase)
  published
    procedure TestNoReloadWhileRelevant;
    procedure TestReloadAfterTTL;
  end;

  { Непригодные ответы и сбои загрузчика: ECurrencyRateLoadError, кэш не тронут. }
  TCBRValutesErrorsTestCase = class(TCBRTestCaseBase)
  protected
    procedure SetUp; override;
    // Подменяет тело фиксированного ответа и проверяет, что сбой не портит кэш.
    procedure CheckBadBody(const ABody: String);
  published
    procedure TestEmptyBody;
    procedure TestBrokenJSON;
    procedure TestArrayInsteadOfObject;
    procedure TestNoValuteField;
    procedure TestValuteNotAnObject;
    procedure TestNoKnownValutes;
    procedure TestEmptyValuteRecordRejected;
    procedure TestValuteRecordWithoutValueRejected;
    procedure TestLoaderFailureMessageKeepsCause;
    procedure TestCheckRelevanceRetriesAndRecovers;
  end;

  { Замена данных при обновлении. }
  TCBRValutesUpdateTestCase = class(TCBRTestCaseBase)
  published
    procedure TestValuteItemIdentitySurvivesUpdate;
    procedure TestValuteMissingFromResponseIsCleared;
    procedure TestLegacyNumericNumCode;
    procedure TestSecondInstanceAfterFirstFreed;
  end;

  { Распознавание названий валют: латиница, кириллица, символы, неизвестные. }
  TCBRNamesTestCase = class(TTestCase)
  private
    procedure CheckNames(const ALabel: String; const ANames: array of String;
      const AExpected: array of TValuteCurrency);
  published
    procedure TestLatinNames;
    procedure TestCyrillicLowercase;
    procedure TestCyrillicUppercase;
    procedure TestCurrencySymbols;
    procedure TestUnknownValues;
    procedure TestSystemCodePageInput;
  end;

  { Одновременные обновления и чтения на одном экземпляре. }
  TCBRThreadsTestCase = class(TCBRTestCaseBase)
  published
    procedure TestConcurrentUpdatesAndReads;
  end;

implementation

const
  { Латинские названия: название -> ожидаемая валюта. }
  LATIN_NAMES: array[0..34] of String = (
    'tjs', 'TJS', 'rmb', 'RMB', 'cny', 'CNY', 'kzt', 'KZT', 'uah', 'UAH',
    'usd', 'USD', 'Usd', 'dollars', 'dollar', 'rub', 'RUB', 'rubles', 'RUBLES',
    'eur', 'EUR', 'euro', 'EURO', 'gbp', 'GBP', 'try', 'TRY', 'Try', 'jpy',
    'JPY', 'uzs', 'UZS', 'kgs', 'KGS', 'hkd');
  LATIN_EXPECTED: array[0..34] of TValuteCurrency = (
    vcTJS, vcTJS, vcCNY, vcCNY, vcCNY, vcCNY, vcKZT, vcKZT, vcUAH, vcUAH,
    vcUSD, vcUSD, vcUSD, vcUSD, vcUSD, vcRUB, vcRUB, vcRUB, vcRUB,
    vcEUR, vcEUR, vcEUR, vcEUR, vcGBP, vcGBP, vcTRY, vcTRY, vcTRY, vcJPY,
    vcJPY, vcUZS, vcUZS, vcKGS, vcKGS, vcHKD);

  { Кириллица строчными. }
  CYR_LOWER: array[0..26] of String = (
    'сомони', 'сомани', 'юань', 'юаней', 'юани', 'тенге', 'гривны', 'гривна',
    'гривен', 'доллар', 'долларов', 'руб', 'рубль', 'рублей', 'рубля', 'рубли',
    'р', 'евро', 'фунт', 'лира', 'лир', 'иена', 'иен', 'сум', 'сом', 'сомов',
    'сома');
  CYR_LOWER_EXPECTED: array[0..26] of TValuteCurrency = (
    vcTJS, vcTJS, vcCNY, vcCNY, vcCNY, vcKZT, vcUAH, vcUAH,
    vcUAH, vcUSD, vcUSD, vcRUB, vcRUB, vcRUB, vcRUB, vcRUB,
    vcRUB, vcEUR, vcGBP, vcTRY, vcTRY, vcJPY, vcJPY, vcUZS, vcKGS, vcKGS,
    vcKGS);

  { Кириллица прописными. }
  CYR_UPPER: array[0..25] of String = (
    'СОМОНИ', 'СОМАНИ', 'ЮАНЬ', 'ЮАНЕЙ', 'ЮАНИ', 'ТЕНГЕ', 'ГРИВНЫ', 'ГРИВНА',
    'ГРИВЕН', 'ДОЛЛАР', 'ДОЛЛАРОВ', 'РУБ', 'РУБЛЬ', 'РУБЛЕЙ', 'РУБЛЯ', 'РУБЛИ',
    'ЕВРО', 'ФУНТ', 'ЛИРА', 'ЛИР', 'ИЕНА', 'ИЕН', 'СУМ', 'СОМ', 'СОМОВ',
    'СОМА');
  CYR_UPPER_EXPECTED: array[0..25] of TValuteCurrency = (
    vcTJS, vcTJS, vcCNY, vcCNY, vcCNY, vcKZT, vcUAH, vcUAH,
    vcUAH, vcUSD, vcUSD, vcRUB, vcRUB, vcRUB, vcRUB, vcRUB,
    vcEUR, vcGBP, vcTRY, vcTRY, vcJPY, vcJPY, vcUZS, vcKGS, vcKGS,
    vcKGS);

  { Символы валют. }
  CURRENCY_SYMBOLS: array[0..7] of String = (
    '₽', '$', '€', '£', '₸', '¥', '₴', '元');
  CURRENCY_SYMBOLS_EXPECTED: array[0..7] of TValuteCurrency = (
    vcRUB, vcUSD, vcEUR, vcGBP, vcKZT, vcJPY, vcUAH, vcCNY);

  { Значения вне словаря. }
  UNKNOWN_NAMES: array[0..5] of String = (
    'xyz', 'XYZ', '', 'тон', 'TON', 'сомоники');

var
  { Общий экземпляр и счётчик ошибок для потокового теста. }
  SharedCBR: TDailyValutes = nil;
  CBRThreadErrors: Integer = 0;

type
  { Крутит обновления и чтения на общем экземпляре. }
  TCBRStressThread = class(TThread)
  protected
    procedure Execute; override;
  end;

procedure TCBRStressThread.Execute;
var
  I: Integer;
  V: Double;
begin
  try
    for I := 1 to 150 do
    begin
      SharedCBR.UpdateData;
      V := SharedCBR.CalcRate(vcUSD, vcEUR);
      if V <= 0 then
        raise Exception.Create('bad rate');
      V := SharedCBR.Valute.USD.Value;
      V := SharedCBR.Valute[vcJPY].Value;
      SharedCBR.CheckRelevance;
    end;
  except
    on E: Exception do
      InterLockedIncrement(CBRThreadErrors);
  end;
end;

{ TCBRTestCaseBase }

procedure TCBRTestCaseBase.SetUp;
begin
  inherited SetUp;
  ResetFakeLoader(FixtureData(FIXTURE_CBR));
  FDaily := TDailyValutes.Create;
  FDaily.Loader := @FakeLoader;
  FDaily.Clock := @FakeClock;
end;

procedure TCBRTestCaseBase.TearDown;
begin
  FreeAndNil(FDaily);
  inherited TearDown;
end;

procedure TCBRTestCaseBase.AssertAmount(const AMessage: String; AActual, AExpected: Double);
begin
  AssertTrue(AMessage + Format(' (got %.6f, expected %.6f)', [AActual, AExpected]),
    SameAmount(AActual, AExpected));
end;

procedure TCBRTestCaseBase.DoUpdateData;
begin
  FDaily.UpdateData;
end;

procedure TCBRTestCaseBase.DoCheckRelevance;
begin
  FDaily.CheckRelevance;
end;

procedure TCBRTestCaseBase.DoCalcRateUSDToRUB;
begin
  FDaily.CalcRate(vcUSD, vcRUB);
end;

procedure TCBRTestCaseBase.DoCalcRateUSDToHKD;
begin
  FDaily.CalcRate(vcUSD, vcHKD);
end;

procedure TCBRTestCaseBase.DoCalcRateUnknownToUSD;
begin
  FDaily.CalcRate(vcUnknown, vcUSD);
end;

{ TCBRValutesDataTestCase }

procedure TCBRValutesDataTestCase.TestFreshInstanceHasNoData;
begin
  AssertTrue('fresh instance has LastUpdate=0', FDaily.LastUpdate = 0);
  AssertTrue('fresh instance is not relevant', not FDaily.IsRelevant);
  AssertEquals('loader not called yet', 0, FakeLoaderCalls);
end;

procedure TCBRValutesDataTestCase.TestRealResponseIsLoaded;
begin
  FDaily.UpdateData;
  AssertEquals('loader called once', 1, FakeLoaderCalls);
  AssertTrue('loader gets the endpoint', FakeLoaderLastURL = EXPECTED_CBR_URL);

  AssertTrue('USD.Value', SameAmount(FDaily.Valute.USD.Value, FIX_USD_VALUE));
  AssertTrue('USD.Previous', SameAmount(FDaily.Valute.USD.Previous, FIX_USD_PREVIOUS));
  AssertEquals('USD.ID', 'R01235', FDaily.Valute.USD.ID);
  AssertEquals('USD.NumCode parsed from "840" string', 840, FDaily.Valute.USD.NumCode);
  AssertEquals('USD.Nominal', 1, FDaily.Valute.USD.Nominal);
  AssertEquals('USD.CharCode', 'USD', FDaily.Valute.USD.CharCode);
  AssertTrue('USD.Name loaded', FDaily.Valute.USD.Name <> '');
  AssertEquals('JPY.Nominal', 100, FDaily.Valute.JPY.Nominal);
  AssertTrue('JPY.Value', SameAmount(FDaily.Valute.JPY.Value, FIX_JPY_VALUE));

  AssertEquals('Date', FIX_DATE, FDaily.Date);
  AssertEquals('PreviousDate', FIX_PREVIOUS_DATE, FDaily.PreviousDate);
  AssertEquals('Timestamp', FIX_TIMESTAMP, FDaily.Timestamp);
  AssertTrue('PreviousURL points to the archive', Pos('cbr-xml-daily.ru', FDaily.PreviousURL) > 0);
  AssertTrue('relevant after update', FDaily.IsRelevant);
end;

procedure TCBRValutesDataTestCase.TestAllKnownValutesAreLoaded;
var
  Cur: TValuteCurrency;
begin
  FDaily.UpdateData;
  for Cur := Succ(vcRUB) to High(TValuteCurrency) do
    AssertTrue('loaded ' + Copy(GetEnumName(TypeInfo(TValuteCurrency), Ord(Cur)), 3, MaxInt),
      (FDaily.Valute[Cur].Nominal > 0) and (FDaily.Valute[Cur].Value > 0));
end;

procedure TCBRValutesDataTestCase.TestCalcRate;
begin
  FDaily.UpdateData;
  AssertAmount('CalcRate USD->RUB', FDaily.CalcRate(vcUSD, vcRUB), FIX_USD_VALUE);
  AssertAmount('CalcRate RUB->USD', FDaily.CalcRate(vcRUB, vcUSD), 1 / FIX_USD_VALUE);
  AssertAmount('CalcRate USD->EUR', FDaily.CalcRate(vcUSD, vcEUR),
    FDaily.Valute.USD.Value / FDaily.Valute.EUR.Value);
  AssertAmount('CalcRate JPY->RUB honours Nominal', FDaily.CalcRate(vcJPY, vcRUB),
    FIX_JPY_VALUE / FDaily.Valute.JPY.Nominal);
  AssertAmount('CalcRate RUB->RUB', FDaily.CalcRate(vcRUB, vcRUB), 1);
end;

procedure TCBRValutesDataTestCase.TestCalcRateWithoutDataRaises;
begin
  AssertException('CalcRate before any data', ECurrencyRateUnavailable, @DoCalcRateUSDToRUB,
    'CBR valutes: no rate for USD');
  AssertException('CalcRate with vcUnknown', ECurrencyRateUnavailable, @DoCalcRateUnknownToUSD,
    'CBR valutes: no rate for Unknown');
  AssertEquals('failed lookups hit no loader', 0, FakeLoaderCalls);
end;

procedure TCBRValutesDataTestCase.TestRubIsBaseCurrency;
begin
  AssertTrue('RUB.Value=1 before any data', SameAmount(FDaily.Valute.RUB.Value, 1));
  FDaily.UpdateData;
  AssertTrue('RUB.Value=1 after update', SameAmount(FDaily.Valute.RUB.Value, 1));
  AssertEquals('RUB.Nominal', 1, FDaily.Valute.RUB.Nominal);
  AssertEquals('RUB.CharCode', 'RUB', FDaily.Valute.RUB.CharCode);
end;

procedure TCBRValutesDataTestCase.TestLastUpdateFollowsClock;
begin
  FDaily.UpdateData;
  AssertTrue('LastUpdate = fake clock', FDaily.LastUpdate = TestStamp);
  FakeClockNow := TestStamp + 1 / 24;
  FDaily.UpdateData;
  AssertTrue('LastUpdate moves with the clock', FDaily.LastUpdate = TestStamp + 1 / 24);
end;

{ TCBRValutesCacheTestCase }

procedure TCBRValutesCacheTestCase.TestNoReloadWhileRelevant;
begin
  FDaily.UpdateData;
  AssertEquals('loader called once', 1, FakeLoaderCalls);
  FDaily.CheckRelevance;
  FDaily.CheckRelevance;
  AssertEquals('no reload while relevant', 1, FakeLoaderCalls);
  FakeClockNow := TestStamp + 3 / 24;
  AssertTrue('still relevant after 3 h', FDaily.IsRelevant);
  FDaily.CheckRelevance;
  AssertEquals('no reload after 3 h', 1, FakeLoaderCalls);
end;

procedure TCBRValutesCacheTestCase.TestReloadAfterTTL;
begin
  FDaily.UpdateData;
  FakeClockNow := TestStamp + 4 / 24 + 1 / 86400;
  AssertTrue('not relevant after 4 h', not FDaily.IsRelevant);
  FDaily.CheckRelevance;
  AssertEquals('reloaded after 4 h', 2, FakeLoaderCalls);
end;

{ TCBRValutesErrorsTestCase }

procedure TCBRValutesErrorsTestCase.SetUp;
begin
  inherited SetUp;
  FDaily.UpdateData;    // свежий кэш, который ошибки не должны тронуть
end;

{ Проверяет, что непригодное тело даёт ECurrencyRateLoadError и не портит данные. }
procedure TCBRValutesErrorsTestCase.CheckBadBody(const ABody: String);
var
  T0: TDateTime;
begin
  T0 := FDaily.LastUpdate;
  FakeLoaderBody := ABody;
  AssertException('bad body raises ECurrencyRateLoadError', ECurrencyRateLoadError, @DoUpdateData);
  AssertTrue('data intact after failure', SameAmount(FDaily.Valute.USD.Value, FIX_USD_VALUE));
  AssertTrue('LastUpdate intact after failure', FDaily.LastUpdate = T0);
end;

procedure TCBRValutesErrorsTestCase.TestEmptyBody;
begin
  CheckBadBody('');
end;

procedure TCBRValutesErrorsTestCase.TestBrokenJSON;
begin
  CheckBadBody('{"Valute":');
end;

procedure TCBRValutesErrorsTestCase.TestArrayInsteadOfObject;
begin
  CheckBadBody('[]');
end;

procedure TCBRValutesErrorsTestCase.TestNoValuteField;
begin
  CheckBadBody('{}');
end;

procedure TCBRValutesErrorsTestCase.TestValuteNotAnObject;
begin
  CheckBadBody('{"Valute":1}');
end;

procedure TCBRValutesErrorsTestCase.TestNoKnownValutes;
begin
  CheckBadBody('{"Valute":{"XXX":{"ID":"1","Nominal":1,"Value":2}}}');
end;

procedure TCBRValutesErrorsTestCase.TestEmptyValuteRecordRejected;
begin
  // Запись без Nominal и Value не считается данными: ответ непригоден, кэш цел.
  CheckBadBody('{"Valute":{"USD":{}}}');
end;

procedure TCBRValutesErrorsTestCase.TestValuteRecordWithoutValueRejected;
begin
  // Нулевой Value — тоже не данные: иначе он перезаписал бы кэш нулём.
  CheckBadBody('{"Valute":{"USD":{"ID":"R01235","NumCode":"840","CharCode":"USD",' +
    '"Nominal":1,"Name":"x","Value":0,"Previous":79}}}');
end;

procedure TCBRValutesErrorsTestCase.TestLoaderFailureMessageKeepsCause;
var
  T0: TDateTime;
  Raised: Boolean;
begin
  T0 := FDaily.LastUpdate;
  FakeLoaderFailWith := EInOutError;
  Raised := False;
  try
    FDaily.UpdateData;
  except
    // Сообщение проверяется вручную, потому что AssertException проверяет
    // только класс и одно вхождение: 'CBR valutes: load failed: EInOutError: boom'.
    on X: ECurrencyRateLoadError do
    begin
      Raised := True;
      AssertTrue('message keeps the cause (class and text)',
        (Pos('EInOutError', X.Message) > 0) and (Pos('boom', X.Message) > 0));
    end;
  end;
  AssertTrue('loader exception raises ECurrencyRateLoadError', Raised);
  AssertTrue('data intact after loader failure', SameAmount(FDaily.Valute.USD.Value, FIX_USD_VALUE));
  AssertTrue('LastUpdate unchanged after loader failure', FDaily.LastUpdate = T0);
end;

procedure TCBRValutesErrorsTestCase.TestCheckRelevanceRetriesAndRecovers;
var
  Calls: Integer;
begin
  FakeClockNow := FDaily.LastUpdate + 5 / 24;
  FakeLoaderFailWith := EInOutError;
  AssertException('CheckRelevance propagates the load error', ECurrencyRateLoadError,
    @DoCheckRelevance, 'CBR valutes: load failed: EInOutError: boom');
  Calls := FakeLoaderCalls;
  AssertException('next CheckRelevance tries again', ECurrencyRateLoadError, @DoCheckRelevance);
  AssertEquals('retry hit the loader again', Calls + 1, FakeLoaderCalls);
  FakeLoaderFailWith := nil;
  DoCheckRelevance;
  AssertTrue('recovers after loader is back', FDaily.IsRelevant);
  AssertTrue('rate available after recovery', SameAmount(FDaily.CalcRate(vcUSD, vcRUB), FIX_USD_VALUE));
end;

{ TCBRValutesUpdateTestCase }

procedure TCBRValutesUpdateTestCase.TestValuteItemIdentitySurvivesUpdate;
var
  Item: TValuteItem;
begin
  FDaily.UpdateData;
  Item := FDaily.Valute.USD;
  FDaily.UpdateData;
  AssertTrue('Valute.USD keeps object identity across updates', FDaily.Valute.USD = Item);
end;

procedure TCBRValutesUpdateTestCase.TestValuteMissingFromResponseIsCleared;
begin
  FDaily.UpdateData;
  // Ответ, где из известных валют осталась одна USD и NumCode числом (старый формат).
  FakeLoaderBody :=
    '{"Date":"d","Valute":{"USD":{"ID":"R01235","NumCode":840,"CharCode":"USD",' +
    '"Nominal":1,"Name":"x","Value":80,"Previous":79}}}';
  FDaily.UpdateData;
  AssertTrue('USD updated', SameAmount(FDaily.Valute.USD.Value, 80));
  AssertTrue('HKD cleared when missing from response',
    (FDaily.Valute.HKD.Value = 0) and (FDaily.Valute.HKD.Nominal = 0));
  AssertException('CalcRate for cleared valute', ECurrencyRateUnavailable, @DoCalcRateUSDToHKD,
    'CBR valutes: no rate for HKD');
  AssertAmount('other rates still work', FDaily.CalcRate(vcUSD, vcRUB), 80);
end;

procedure TCBRValutesUpdateTestCase.TestLegacyNumericNumCode;
begin
  FakeLoaderBody :=
    '{"Valute":{"USD":{"ID":"R01235","NumCode":840,"CharCode":"USD",' +
    '"Nominal":1,"Name":"x","Value":83,"Previous":82}}}';
  FDaily.UpdateData;
  AssertEquals('NumCode accepted as number too', 840, FDaily.Valute.USD.NumCode);
end;

procedure TCBRValutesUpdateTestCase.TestSecondInstanceAfterFirstFreed;
var
  D2: TDailyValutes;
begin
  D2 := TDailyValutes.Create;
  D2.Loader := @FakeLoader;
  D2.Clock := @FakeClock;
  FDaily.UpdateData;
  FreeAndNil(FDaily);
  FDaily := D2;
  FDaily.UpdateData;
  AssertAmount('second instance works after first is freed', FDaily.CalcRate(vcUSD, vcRUB),
    FIX_USD_VALUE);
  AssertTrue('global RUB base rate', _CBRDailyValutes.Valute.RUB.Value = 1);
end;

{ TCBRNamesTestCase }

procedure TCBRNamesTestCase.CheckNames(const ALabel: String; const ANames: array of String;
  const AExpected: array of TValuteCurrency);
var
  I: Integer;
begin
  AssertEquals(ALabel + ': array sizes match', Length(ANames), Length(AExpected));
  for I := 0 to High(ANames) do
    AssertEquals(ALabel + ' "' + ANames[I] + '"', Ord(AExpected[I]),
      Ord(StrToValuteCurrency(ANames[I])));
end;

procedure TCBRNamesTestCase.TestLatinNames;
begin
  CheckNames('latin', LATIN_NAMES, LATIN_EXPECTED);
end;

procedure TCBRNamesTestCase.TestCyrillicLowercase;
begin
  CheckNames('cyrillic lowercase', CYR_LOWER, CYR_LOWER_EXPECTED);
end;

procedure TCBRNamesTestCase.TestCyrillicUppercase;
begin
  CheckNames('cyrillic uppercase', CYR_UPPER, CYR_UPPER_EXPECTED);
end;

procedure TCBRNamesTestCase.TestCurrencySymbols;
begin
  CheckNames('symbols', CURRENCY_SYMBOLS, CURRENCY_SYMBOLS_EXPECTED);
end;

procedure TCBRNamesTestCase.TestUnknownValues;
var
  I: Integer;
begin
  for I := 0 to High(UNKNOWN_NAMES) do
    AssertEquals('unknown "' + UNKNOWN_NAMES[I] + '"', Ord(vcUnknown),
      Ord(StrToValuteCurrency(UNKNOWN_NAMES[I])));
end;

procedure TCBRNamesTestCase.TestSystemCodePageInput;
var
  W: WideString;
  S: String;
begin
  if (DefaultSystemCodePage = 0) or (DefaultSystemCodePage = CP_UTF8) then
    AssertTrue('not applicable: system code page is UTF-8', True)
  else
  begin
    // «СОМОНИ» в системной кодовой странице (CP1251 на русской Windows).
    W := WideChar($0421) + WideChar($041E) + WideChar($041C) + WideChar($041E) +
      WideChar($041D) + WideChar($0418);
    // Перекодировка WideString -> String в системную кодовую страницу — суть проверки.
    {$PUSH}{$WARN 4105 OFF}
    S := W;
    {$POP}
    if Pos('?', S) > 0 then
      // Страница без кириллицы (CP1252 на западных Windows, в том числе CI):
      // символы заменены на '?', проверять нечего.
      AssertTrue('not applicable: system code page cannot hold Cyrillic', True)
    else
      AssertEquals('somoni in system code page', Ord(vcTJS), Ord(StrToValuteCurrency(S)));
  end;
end;

{ TCBRThreadsTestCase }

procedure TCBRThreadsTestCase.TestConcurrentUpdatesAndReads;
var
  Threads: array[0..7] of TThread;
  I: Integer;
begin
  FakeLoaderDelayMs := 1;
  SharedCBR := FDaily;
  CBRThreadErrors := 0;
  try
    FDaily.UpdateData;
    for I := Low(Threads) to High(Threads) do
      Threads[I] := TCBRStressThread.Create(False);
    for I := Low(Threads) to High(Threads) do
    begin
      Threads[I].WaitFor;
      Threads[I].Free;
    end;
  finally
    SharedCBR := nil;
    FakeLoaderDelayMs := 0;
  end;
  AssertEquals('no thread errors', 0, CBRThreadErrors);
  AssertAmount('rate correct after stress', FDaily.CalcRate(vcUSD, vcRUB), FIX_USD_VALUE);
end;

initialization
  RegisterTests('CurrencyRates.CBR', [
    TCBRValutesDataTestCase,
    TCBRValutesCacheTestCase,
    TCBRValutesErrorsTestCase,
    TCBRValutesUpdateTestCase,
    TCBRNamesTestCase,
    TCBRThreadsTestCase
    ]);

end.

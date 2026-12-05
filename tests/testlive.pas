{ Живые запросы к источникам — вне основного набора: тесты регистрируются, только
  когда задана переменная окружения CURRENCYRATES_LIVE=1 (прогон по расписанию в CI
  или ручной запуск). Ключ CryptoCompare берётся из CRYPTOCOMPARE_API_KEY; без него
  проверяется только ЦБ РФ. Настоящий HTTPS требует OpenSSL 1.1 при FPC 3.2.2. }
unit testlive;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpcunit, testregistry,
  cbrvalutes, cryptocompare
  ;

type

  { Живой cbr-xml-daily.ru. }
  TCBRLiveTestCase = class(TTestCase)
  protected
    FDaily: TDailyValutes;
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRealCBREndpoint;
  end;

  { Живой min-api.cryptocompare.com с ключом из окружения. }
  TCCApiLiveTestCase = class(TTestCase)
  protected
    FCC: TCryptoCompare;
    procedure SetUp; override;
    procedure TearDown; override;
  published
    procedure TestRealCryptoCompare;
  end;

implementation

const
  LIVE_ENV = 'CURRENCYRATES_LIVE';
  CC_KEY_ENV = 'CRYPTOCOMPARE_API_KEY';

{ TCBRLiveTestCase }

procedure TCBRLiveTestCase.SetUp;
begin
  inherited SetUp;
  FDaily := TDailyValutes.Create;    // настоящий загрузчик и часы
end;

procedure TCBRLiveTestCase.TearDown;
begin
  FreeAndNil(FDaily);
  inherited TearDown;
end;

procedure TCBRLiveTestCase.TestRealCBREndpoint;
begin
  FDaily.UpdateData;
  AssertTrue('Date filled', FDaily.Date <> '');
  AssertTrue('USD.Value positive', FDaily.Valute.USD.Value > 0);
  AssertTrue('CalcRate USD->RUB positive', FDaily.CalcRate(vcUSD, vcRUB) > 0);
end;

{ TCCApiLiveTestCase }

procedure TCCApiLiveTestCase.SetUp;
begin
  inherited SetUp;
  FCC := TCryptoCompare.Create;
  FCC.APIKey := GetEnvironmentVariable(CC_KEY_ENV);
end;

procedure TCCApiLiveTestCase.TearDown;
begin
  FreeAndNil(FCC);
  inherited TearDown;
end;

procedure TCCApiLiveTestCase.TestRealCryptoCompare;
begin
  FCC.UpdateData;
  AssertTrue('BTC->USD positive', FCC.CryptoCompare['BTC', 'USD'] > 0);
  AssertTrue('XRP->USD positive', FCC.CryptoCompare['XRP', 'USD'] > 0);
end;

initialization
  if GetEnvironmentVariable(LIVE_ENV) = '1' then
  begin
    RegisterTests('CurrencyRates.Live', [TCBRLiveTestCase]);
    if GetEnvironmentVariable(CC_KEY_ENV) <> '' then
      RegisterTests('CurrencyRates.Live', [TCCApiLiveTestCase]);
  end;

end.

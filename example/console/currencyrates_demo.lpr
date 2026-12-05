{ Консольная демонстрация CurrencyRates: живые курсы ЦБ РФ (cbr-xml-daily.ru)
  и, при заданном ключе в переменной окружения CRYPTOCOMPARE_API_KEY, курсы
  CryptoCompare. Показывает и контракт ошибок: сбой источника ловится как
  ECurrencyRateError, программа не падает. Сборка: lazbuild currencyrates_demo.lpi.
  Для HTTPS при FPC 3.2.2 рядом нужен OpenSSL 1.1 (libssl.so.1.1 /
  libssl-1_1-x64.dll + libcrypto-1_1-x64.dll). }
program currencyrates_demo;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes, SysUtils, typinfo,
  currencyratesbase, cbrvalutes, cryptocompare
  ;

var
  CBR: TDailyValutes;
  CC: TCryptoCompare;
  Key: String;
begin
  CBR := TDailyValutes.Create;
  try
    try
      CBR.CheckRelevance;
      WriteLn('CBR daily valutes for ', CBR.Date);
      WriteLn('  USD: ', CBR.Valute.USD.Value:0:4, ' RUB');
      WriteLn('  EUR: ', CBR.Valute.EUR.Value:0:4, ' RUB');
      WriteLn('  JPY: ', CBR.Valute.JPY.Value:0:4, ' RUB per ',
        CBR.Valute.JPY.Nominal, ' JPY');
      WriteLn('  USD->EUR: ', CBR.CalcRate(vcUSD, vcEUR):0:6);
      WriteLn('  "тенге" resolves to ',
        GetEnumName(TypeInfo(TValuteCurrency), Ord(StrToValuteCurrency('тенге'))));
    except
      on E: ECurrencyRateError do
        WriteLn('CBR failed: ', E.ClassName, ': ', E.Message);
    end;
  finally
    CBR.Free;
  end;

  CC := TCryptoCompare.Create;
  try
    Key := GetEnvironmentVariable('CRYPTOCOMPARE_API_KEY');
    if Key = '' then
      WriteLn('CryptoCompare: set CRYPTOCOMPARE_API_KEY to fetch crypto rates')
    else
    begin
      CC.APIKey := Key;
      try
        CC.CheckRelevance;
        WriteLn('BTC->USD: ', CC.CryptoCompare['BTC', 'USD']:0:8);
        WriteLn('XRP->RUB: ', CC.CryptoCompare['XRP', 'RUB']:0:8);
        try
          // Пара, которую pricemulti больше не отдаёт: демонстрация ECurrencyRateUnavailable.
          WriteLn('TON->USD: ', CC.CryptoCompare['TON', 'USD']:0:8);
        except
          on E: ECurrencyRateUnavailable do
            WriteLn('TON->USD: unavailable (', E.Message, ')');
        end;
      except
        on E: ECurrencyRateError do
          WriteLn('CryptoCompare failed: ', E.ClassName, ': ', E.Message);
      end;
    end;
  finally
    CC.Free;
  end;
end.

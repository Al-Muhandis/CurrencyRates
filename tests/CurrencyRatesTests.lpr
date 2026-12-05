program CurrencyRatesTests;

{$mode objfpc}{$H+}

uses
  {$IFDEF UNIX}
  cthreads,    // потоковые тесты под Unix
  {$ENDIF}
  Classes, consoletestrunner, testhelpers, testcbrvalutes, testcryptocompare, testlive
  ;

type

  { TCurrencyRatesTestRunner }

  TCurrencyRatesTestRunner = class(TTestRunner)
  protected
    // override the protected methods of TTestRunner to customize its behavior
  end;

var
  Application: TCurrencyRatesTestRunner;

begin
  Application := TCurrencyRatesTestRunner.Create(nil);
  Application.Initialize;
  Application.Title := 'CurrencyRates FPCUnit console test runner';
  Application.Run;
  Application.Free;
end.

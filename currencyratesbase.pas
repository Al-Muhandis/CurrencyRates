unit currencyratesbase;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils
  ;

type

  { Курс получить нельзя: базовый класс ошибок библиотеки. }
  ECurrencyRateError = class(Exception);

  { Источник не ответил или прислал непригодный ответ: сеть, HTTP, пустое или битое тело. }
  ECurrencyRateLoadError = class(ECurrencyRateError);

  { По запрошенной валюте нет данных: курс ещё не загружен либо пара не поддерживается. }
  ECurrencyRateUnavailable = class(ECurrencyRateError);

  { Загрузчик тела ответа по URL. AHeaders — строки «Имя: значение» либо nil.
    Исключение означает сбой загрузки. }
  TResponseLoader = function(const AURL: String; AHeaders: TStrings): String;

  { Часы: текущий момент, по нему считается срок кэша. }
  TClock = function: TDateTime;

const
  // Таймауты загрузчика по умолчанию, мс.
  HTTP_CONNECT_TIMEOUT = 15000;
  HTTP_IO_TIMEOUT = 30000;
  HTTP_USER_AGENT = 'CurrencyRates/1.0 (Free Pascal fphttpclient)';

{ Загрузчик по умолчанию: TFPHTTPClient с таймаутами. HTTPS работает, потому что здесь
  подключён opensslsockets — без него TFPHTTPClient начиная с FPC 3.2.2 не умеет HTTPS. }
function HTTPResponseLoader(const AURL: String; AHeaders: TStrings): String;

implementation

uses
  fphttpclient, opensslsockets
  ;

const
  // Коды, для которых источник поясняет причину в теле (например, «API key required»).
  HTTP_RESPONSE_CODES: array[0..9] of Integer = (200, 400, 401, 403, 404, 429, 500, 502, 503, 504);

procedure AddHeaderLine(Client: TFPHTTPClient; const ALine: String);
var
  aPos: Integer;
begin
  aPos:=Pos(':', ALine);
  if aPos>0 then
    Client.AddHeader(Trim(Copy(ALine, 1, aPos-1)), Trim(Copy(ALine, aPos+1, MaxInt)));
end;

function HTTPResponseLoader(const AURL: String; AHeaders: TStrings): String;
var
  Client: TFPHTTPClient;
  Stream: TMemoryStream;
  i: Integer;
begin
  Stream:=TMemoryStream.Create;
  Client:=TFPHTTPClient.Create(nil);
  try
    Client.ConnectTimeout:=HTTP_CONNECT_TIMEOUT;
    Client.IOTimeout:=HTTP_IO_TIMEOUT;
    Client.AddHeader('User-Agent', HTTP_USER_AGENT);
    if Assigned(AHeaders) then
      for i:=0 to AHeaders.Count-1 do
        AddHeaderLine(Client, AHeaders[i]);
    // Тело нужно и при ошибке: источник поясняет в нём причину.
    Client.HTTPMethod('GET', AURL, Stream, HTTP_RESPONSE_CODES);
    SetLength(Result, Stream.Size);
    if Stream.Size>0 then
    begin
      Stream.Position:=0;
      Stream.ReadBuffer(Result[1], Stream.Size);
    end;
    if (Client.ResponseStatusCode div 100)<>2 then
      raise ECurrencyRateLoadError.CreateFmt('HTTP %d: %s', [Client.ResponseStatusCode, Copy(Result, 1, 200)]);
  finally
    Client.Free;
    Stream.Free;
  end;
end;

end.

unit cryptocompare;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fpjson, currencyratesbase
  ;

type

  { TCryptoCompare }

  TCryptoCompare = class
  private
    FAPIKey: String;
    FCriticalSection: TRTLCriticalSection;
    FUpdateLock: TRTLCriticalSection;
    FJSON: TJSONObject;
    FLastUpdate: TDateTime;
    FLoader: TResponseLoader;
    FClock: TClock;
    function CurrentTime: TDateTime;
    function Fetch(const AURL: String; AHeaders: TStrings): String;
    function GetCryptoCompare(aCodeIn: String; aCodeOut: String): Double;
    function GetJSONReply: TJSONObject;
    function GetLastUpdate: TDateTime;
    procedure LoadData;
  protected
  public
    constructor Create;
    destructor Destroy; override;
    function IsRelevant: Boolean; 
    { Обновляет данные, если кэш устарел. Сбой загрузки — ECurrencyRateLoadError,
      прежние данные остаются на месте. }
    procedure CheckRelevance;
    procedure UpdateData;
    property APIKey: String read FAPIKey write FAPIKey;
    { Стоимость 1 единицы aCodeIn в aCodeOut. Данных нет — ECurrencyRateUnavailable;
      устаревший кэш сначала обновляется: обращение может сходить в сеть (нужен ключ)
      и выбросить ECurrencyRateLoadError. }
    property CryptoCompare[aCodeIn: String; aCodeOut: String]: Double read GetCryptoCompare;
    { Ответ API; действует до следующего обновления. Устаревший кэш обновляется,
      как у CryptoCompare[...] — обращение тоже может сходить в сеть. }
    property JSONReply: TJSONObject read GetJSONReply;
    // Точки внедрения; nil — HTTPResponseLoader и Now.
    property Loader: TResponseLoader read FLoader write FLoader;
    property Clock: TClock read FClock write FClock;
    // Момент последнего успешного обновления; 0 — данных ещё нет.
    property LastUpdate: TDateTime read GetLastUpdate;
  end;

var
  _CryptoCompare: TCryptoCompare;

implementation

uses
  DateUtils, jsonparser, jsonscanner
  ;

const
  // Ключ уходит заголовком authorization: параметр apikey в URL источник больше не принимает.
  CC_ENDPOINT='https://min-api.cryptocompare.com/data/pricemulti?fsyms=BTC,ETH,PASC,XRP,BCH,LTC,TON,ETC&tsyms=USD,EUR,RUB';
  CC_TTL = 1/24/2;  // Меньше 1/2 часа
  SNoAPIKey = 'CryptoCompare API: no API key specified';
  SLoadFailed = 'CryptoCompare: load failed: ';
  SBadResponse = 'CryptoCompare: response is not a JSON object';
  SAPIError = 'CryptoCompare API: %s';
  SNoPrices = 'CryptoCompare: response has no price data';
  SRateUnavailable = 'CryptoCompare: no rate for %s/%s';

{ TCryptoCompare }

constructor TCryptoCompare.Create;
begin
  InitCriticalSection(FCriticalSection);
  InitCriticalSection(FUpdateLock);
end;

destructor TCryptoCompare.Destroy;
begin
  DoneCriticalSection(FCriticalSection);
  DoneCriticalSection(FUpdateLock);
  FJSON.Free;
  inherited Destroy;
end;

function TCryptoCompare.Fetch(const AURL: String; AHeaders: TStrings): String;
begin
  if Assigned(FLoader) then
    Result:=FLoader(AURL, AHeaders)
  else
    Result:=HTTPResponseLoader(AURL, AHeaders);
end;

function TCryptoCompare.CurrentTime: TDateTime;
begin
  if Assigned(FClock) then
    Result:=FClock()
  else
    Result:=Now;
end;

function TCryptoCompare.GetLastUpdate: TDateTime;
begin
  EnterCriticalSection(FCriticalSection);
  try
    Result:=FLastUpdate;
  finally
    LeaveCriticalSection(FCriticalSection);
  end;
end;

// Проверяет, что в ответе есть хотя бы одна монета с хотя бы одним числовым
// курсом: пустой или безценный объект иначе на полчаса заменил бы хорошие данные.
function HasPriceData(J: TJSONObject): Boolean;
var
  i, k: Integer;
  JC: TJSONData;
begin
  Result:=False;
  for i:=0 to J.Count-1 do
  begin
    JC:=J.Items[i];
    if JC is TJSONObject then
      for k:=0 to TJSONObject(JC).Count-1 do
        if TJSONObject(JC).Items[k] is TJSONNumber then
          Exit(True);
  end;
end;

// Разбирает ответ pricemulti. Ошибка источника приходит и с кодом 200 — в новом виде
//   {"Err":{"message":"..."}} и в устаревшем {"Response":"Error","Message":"..."}:
// обе превращаются в ECurrencyRateLoadError с текстом источника.
function ParseCCResponse(const S: String): TJSONObject;
var
  J, JE: TJSONData;
  aMessage: String;
begin
  try
    J:=GetJSON(S);
  except
    J:=nil;        // битое тело — сбой источника, а не программы
  end;
  if not (J is TJSONObject) then
  begin
    J.Free;
    raise ECurrencyRateLoadError.Create(SBadResponse);
  end;
  aMessage:='';
  JE:=TJSONObject(J).FindPath('Err.message');
  if JE is TJSONString then
    aMessage:=JE.AsString
  else
  begin
    JE:=TJSONObject(J).FindPath('Response');
    if (JE is TJSONString) and SameText(JE.AsString, 'Error') then
    begin
      aMessage:='unknown error';
      JE:=TJSONObject(J).FindPath('Message');
      if JE is TJSONString then
        aMessage:=JE.AsString;
    end;
  end;
  if aMessage<>'' then
  begin
    J.Free;
    raise ECurrencyRateLoadError.CreateFmt(SAPIError, [aMessage]);
  end;
  if not HasPriceData(TJSONObject(J)) then
  begin
    J.Free;
    raise ECurrencyRateLoadError.Create(SNoPrices);
  end;
  Result:=TJSONObject(J);
end;

{ Загружает и разбирает ответ, затем под секцией подменяет его: пока подмена не
  произошла, читаются прежние данные. Сбой — ECurrencyRateLoadError, кэш не тронут. }
procedure TCryptoCompare.LoadData;
var
  S: String;
  aHeaders: TStringList;
  aJSON, aOld: TJSONObject;
  aNow: TDateTime;
begin
  if FAPIKey.IsEmpty then
    raise ECurrencyRateLoadError.Create(SNoAPIKey);
  aHeaders:=TStringList.Create;
  try
    aHeaders.Add('authorization: Apikey '+FAPIKey);
    try
      S:=Fetch(CC_ENDPOINT, aHeaders);
    except
      on E: ECurrencyRateError do
        raise;
      on E: Exception do
        raise ECurrencyRateLoadError.Create(SLoadFailed+E.ClassName+': '+E.Message);
    end;
  finally
    aHeaders.Free;
  end;
  try
    aJSON:=ParseCCResponse(S);
  except
    on E: ECurrencyRateError do
      raise;
    on E: Exception do
      raise ECurrencyRateLoadError.Create(SLoadFailed+E.Message);
  end;
  aNow:=CurrentTime;
  EnterCriticalSection(FCriticalSection);
  try
    aOld:=FJSON;
    FJSON:=aJSON;
    FLastUpdate:=aNow;
  finally
    LeaveCriticalSection(FCriticalSection);
  end;
  aOld.Free;
end;

function TCryptoCompare.IsRelevant: Boolean;
begin
  EnterCriticalSection(FCriticalSection);
  try
    Result:=CurrentTime-FLastUpdate<CC_TTL;  // Меньше 1/2 часа
  finally
    LeaveCriticalSection(FCriticalSection);
  end;
end;

procedure TCryptoCompare.CheckRelevance;
begin
  if IsRelevant then
    Exit;
  // Одна загрузка в один момент; пока ждали, другой поток мог уже обновить.
  EnterCriticalSection(FUpdateLock);
  try
    if not IsRelevant then
      LoadData;
  finally
    LeaveCriticalSection(FUpdateLock);
  end;
end;

procedure TCryptoCompare.UpdateData;
begin
  EnterCriticalSection(FUpdateLock);
  try
    LoadData;
  finally
    LeaveCriticalSection(FUpdateLock);
  end;
end;

{ Значения ищутся под секцией: одновременно их может подменять LoadData. }
function TCryptoCompare.GetCryptoCompare(aCodeIn: String; aCodeOut: String): Double;
var
  aCC: TJSONObject;
  aRate: Double;
const
  CCODE='USD';
begin
  aCodeIn:=UpperCase(aCodeIn);
  aCodeOut:=UpperCase(aCodeOut);
  if SameStr(aCodeIn, aCodeOut) then
    Exit(1);
  CheckRelevance;    // может выбросить ECurrencyRateLoadError
  EnterCriticalSection(FCriticalSection);
  try
    Result:=0;
    // 0.0, а не 0: с целым литералом выбирается перегрузка Integer и цена обрезается до целой.
    if FJSON.Find(aCodeIn, aCC) then
    begin
      Result:=aCC.Get(aCodeOut, 0.0);
      if Result=0 then
      begin
        aRate:=aCC.Get(CCODE, 0.0);
        if FJSON.Find(aCodeOut, aCC) then
        begin
          Result:=aCC.Get(CCODE, 0.0);
          if Result<>0 then
            Result:=aRate/Result;
        end;
      end;
    end
    else if FJSON.Find(aCodeOut, aCC) then
    begin
      Result:=aCC.Get(aCodeIn, 0.0);
      if Result<>0 then
        Result:=1/Result;
    end;
    if Result=0 then
      raise ECurrencyRateUnavailable.CreateFmt(SRateUnavailable, [aCodeIn, aCodeOut]);
  finally
    LeaveCriticalSection(FCriticalSection);
  end;
end;

function TCryptoCompare.GetJSONReply: TJSONObject;
begin
  CheckRelevance;
  EnterCriticalSection(FCriticalSection);
  try
    Result:=FJSON;
  finally
    LeaveCriticalSection(FCriticalSection);
  end;
end;

initialization
  _CryptoCompare:=TCryptoCompare.Create;

finalization
  _CryptoCompare.Free;

end.


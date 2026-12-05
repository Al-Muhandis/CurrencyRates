unit cbrvalutes;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, fgl, currencyratesbase
  ;

type

  TValuteCurrency = (vcUnknown, vcRUB, vcUSD, vcEUR, vcGBP, vcKZT, vcTRY, vcJPY, vcCNY, vcTJS, vcUZS, vcUAH, vcKGS,
    vcHKD);

  { TValuteItem }

  TValuteItem = class
  private
    FCharCode: String;
    FID: String;
    FName: String;
    FNominal: Word;
    FNumCode: Word;
    FPrevious: Double;
    FValue: Double;
  published
    property ID: String read FID write FID;
    property NumCode: Word read FNumCode write FNumCode;
    property CharCode: String read FCharCode write FCharCode;
    property Nominal: Word read FNominal write FNominal;
    property Name: String read FName write FName;
    property Value: Double read FValue write FValue;
    property Previous: Double read FPrevious write FPrevious;
  end;

  TValuteItemList = specialize TFPGObjectList<TValuteItem>;

  { TValuteList }

  TValuteList = class
  private
    FLock: TRTLCriticalSection;
    FValuteItems: TValuteItemList;
    function GetRUB: TValuteItem;
    function GetValutes(Index: TValuteCurrency): TValuteItem;
  public
    constructor Create;
    destructor Destroy; override;
    // Секция данных о курсах: под ней обновляются и читаются значения.
    procedure Lock;
    procedure Unlock;
    property Valutes[Index: TValuteCurrency]: TValuteItem read GetValutes; default;
    property RUB: TValuteItem read GetRUB;
  published
    property USD: TValuteItem index vcUSD read GetValutes;
    property EUR: TValuteItem index vcEUR read GetValutes;
    property GBP: TValuteItem index vcGBP read GetValutes;
    property KZT: TValuteItem index vcKZT read GetValutes;
    property &TRY: TValuteItem index vcTRY read GetValutes;
    property JPY: TValuteItem index vcJPY read GetValutes;
    property CNY: TValuteItem index vcCNY read GetValutes;
    property TJS: TValuteItem index vcTJS read GetValutes;
    property UZS: TValuteItem index vcUZS read GetValutes;
    property UAH: TValuteItem index vcUAH read GetValutes;
    property KGS: TValuteItem index vcKGS read GetValutes;
    property HKD: TValuteItem index vcHKD read GetValutes;
  end;

  { TDailyValutes }

  TDailyValutes = class
  private
    FDate: String;
    FPreviousDate: String;
    FPreviousURL: String;
    FTimeStamp: String;
    FValute: TValuteList;
    FLastUpdate: TDateTime;
    FLoader: TResponseLoader;
    FClock: TClock;
    FUpdateLock: TRTLCriticalSection;
    function CurrentTime: TDateTime;
    function Fetch(const AURL: String; AHeaders: TStrings): String;
    function GetLastUpdate: TDateTime;
    procedure LoadData;
  public
    constructor Create;
    destructor Destroy; override;
    function IsRelevant: Boolean;
    { Обновляет данные, если кэш устарел. Сбой загрузки — ECurrencyRateLoadError,
      прежние данные остаются на месте. }
    procedure CheckRelevance;
    procedure UpdateData;
    { Стоимость 1 единицы InCurrency в OutCurrency. Данных нет — ECurrencyRateUnavailable;
      кэш сама не обновляет. }
    function CalcRate(InCurrency, OutCurrency: TValuteCurrency): Double;
    // Точки внедрения; nil — HTTPResponseLoader и Now.
    property Loader: TResponseLoader read FLoader write FLoader;
    property Clock: TClock read FClock write FClock;
    // Момент последнего успешного обновления; 0 — данных ещё нет.
    property LastUpdate: TDateTime read GetLastUpdate;
  published
    property Date: String read FDate write FDate;
    property PreviousDate: String read FPreviousDate write FPreviousDate;
    property PreviousURL: String read FPreviousURL write FPreviousURL;
    property Timestamp: String read FTimeStamp write FTimestamp;
    property Valute: TValuteList read FValute write FValute;
  end;

var
  _CBRDailyValutes: TDailyValutes;
  // Устарела: экземпляры синхронизируются собственными секциями, оставлена для совместимости.
  CriticalSectionCBR: TRTLCriticalSection;

function StrToValuteCurrency(const aValute: String): TValuteCurrency;

implementation

uses
  DateUtils, fpjson, jsonparser, jsonscanner, typinfo
  ;

const
  CBR_ENDPOINT='https://www.cbr-xml-daily.ru/daily_json.js';
  CBR_TTL = 1/6;  // Меньше 4 часов
  SLoadFailed = 'CBR valutes: load failed: ';
  SBadResponse = 'CBR valutes: response is not a JSON object with Valute data';
  SNoValutes = 'CBR valutes: response has no known valutes';
  SRateUnavailable = 'CBR valutes: no rate for %s';

// Байты предполагаются UTF-8, как и литералы этого юнита, поэтому здесь обычный String,
// но без перекодировок по пути: иначе FPC молча конвертирует их в системную кодовую
// страницу. Селектор case не должен быть RawByteString — тогда сравнение с литералами
// идёт не побайтово.

{ То же имя строчными буквами: латиница и кириллица. AnsiLowerCase не годится: на
  Windows он идёт через системную кодовую страницу и портит UTF-8-байты, из-за чего
  кириллические названия не распознавались вовсе. }
function FoldValuteName(const aValue: String): String;
var
  i, aCode: Integer;
begin
  Result:=aValue;
  i:=1;
  while i<=Length(Result) do
  begin
    case Ord(Result[i]) of
      Ord('A')..Ord('Z'):
        Result[i]:=Chr(Ord(Result[i])+32);
      $D0, $D1:    // ведущий байт двухбайтовых последовательностей U+0400..U+07FF
        if i<Length(Result) then
        begin
          aCode:=((Ord(Result[i]) and $1F) shl 6) or (Ord(Result[i+1]) and $3F);
          case aCode of
            $0410..$042F: Inc(aCode, $20);    // А..Я
            $0400..$040F: Inc(aCode, $50);    // Ѐ..Џ, включая Ё
          else
            aCode:=0;                          // оставь как есть
          end;
          if aCode>0 then
          begin
            Result[i]:=Chr($C0 or (aCode shr 6));
            Result[i+1]:=Chr($80 or (aCode and $3F));
          end;
          Inc(i);
        end;
    end;
    Inc(i);
  end;
end;

{ Строка в системной кодовой странице, перекодированная в UTF-8. }
function FromSystemCodePage(const aValue: String): String;
var
  S: RawByteString;
begin
  S:=aValue;
  SetCodePage(S, DefaultSystemCodePage, False);    // пометить, в какой кодировке байты
  SetCodePage(S, CP_UTF8, True);                   // перекодировать
  SetCodePage(S, CP_ACP, False);                   // вернуть в обычный String без обратной перекодировки
  Result:=S;
end;

function MatchValute(const aName: String): TValuteCurrency;
begin
  case aName of
    'rub', 'руб', 'р', '₽', 'rubles', 'ruble', 'рублей', 'рубль', 'рубля', 'рубли': Result:=vcRUB;
    'usd', 'долларов', '$', 'dollars', 'dollar', 'доллар':                          Result:=vcUSD;
    'eur', 'euro', 'евро', '€':                                                     Result:=vcEUR;
    'gbp', 'фунт', '£':                                                             Result:=vcGBP;
    'kzt', 'тенге', '₸':                                                            Result:=vcKZT;
    'try', 'лира', 'лир':                                                           Result:=vcTRY;
    'jpy', 'иена', '¥', 'иен':                                                      Result:=vcJPY;
    'cny', 'юань', 'юаней', 'rmb', 'юани', '元':                                    Result:=vcCNY;
    'tjs', 'сомони', 'сомани':                                                      Result:=vcTJS;
    'uzs', 'сум':                                                                   Result:=vcUZS;
    'uah', 'гривны', 'гривна', 'гривен', '₴':                                       Result:=vcUAH;
    'kgs', 'сом', 'сомов', 'сома':                                                  Result:=vcKGS;
    'hkd':                                                                          Result:=vcHKD;
  else
    Result:=vcUnknown;
  end;
end;

function StrToValuteCurrency(const aValute: String): TValuteCurrency;
begin
  Result:=MatchValute(FoldValuteName(aValute));
  // Строка может прийти в системной кодовой странице, а не в UTF-8 (например, из Win32).
  if (Result=vcUnknown) and (DefaultSystemCodePage<>0) and (DefaultSystemCodePage<>CP_UTF8) then
    Result:=MatchValute(FoldValuteName(FromSystemCodePage(aValute)));
end;

function ValuteName(AValue: TValuteCurrency): String;
begin
  Result:=Copy(GetEnumName(TypeInfo(TValuteCurrency), Ord(AValue)), 3, MaxInt);
end;

function HasRate(AItem: TValuteItem): Boolean;
begin
  Result:=(AItem.Nominal>0) and (AItem.Value>0);
end;

function JSONText(AObject: TJSONObject; const AName: String): String;
var
  JF: TJSONData;
begin
  JF:=AObject.FindPath(AName);
  if JF is TJSONString then
    Result:=JF.AsString
  else
    Result:=EmptyStr;
end;

function JSONInt(AObject: TJSONObject; const AName: String): Int64;
var
  JF: TJSONData;
begin
  Result:=0;
  JF:=AObject.FindPath(AName);
  if (JF is TJSONNumber) or (JF is TJSONString) then
    try
      Result:=JF.AsInt64;
    except
      Result:=0;    // не число — как отсутствие поля
    end;
end;

function JSONFloat(AObject: TJSONObject; const AName: String): Double;
var
  JF: TJSONData;
begin
  Result:=0;
  JF:=AObject.FindPath(AName);
  if (JF is TJSONNumber) or (JF is TJSONString) then
    try
      Result:=JF.AsFloat;
    except
      Result:=0;    // не число — как отсутствие поля
    end;
end;

procedure CopyValute(Dst, Src: TValuteItem);
begin
  Dst.FID:=Src.FID;
  Dst.FNumCode:=Src.FNumCode;
  Dst.FCharCode:=Src.FCharCode;
  Dst.FNominal:=Src.FNominal;
  Dst.FName:=Src.FName;
  Dst.FValue:=Src.FValue;
  Dst.FPrevious:=Src.FPrevious;
end;

{ Разбирает ответ daily_json.js. Значения известных валют складывает в aItems по
  Ord(TValuteCurrency), nil — валюты нет в ответе. Запись без положительных Nominal
  и Value считается отсутствующей: нули в кэш не попадают. Непригодный ответ —
  ECurrencyRateLoadError. }
procedure ParseCBRResponse(const aJSON: String; aItems: TValuteItemList;
  var aDate, aPreviousDate, aPreviousURL, aTimestamp: String);
var
  J, JValutes, JItem: TJSONData;
  aCode: String;
  aCur: TValuteCurrency;
  aItem: TValuteItem;
  i, aParsed: Integer;
begin
  try
    J:=GetJSON(aJSON);
  except
    J:=nil;        // битое тело — сбой источника, а не программы
  end;
  if not (J is TJSONObject) then
  begin
    J.Free;
    raise ECurrencyRateLoadError.Create(SBadResponse);
  end;
  try
    JValutes:=TJSONObject(J).FindPath('Valute');
    if not (JValutes is TJSONObject) then
      raise ECurrencyRateLoadError.Create(SBadResponse);
    aDate:=JSONText(TJSONObject(J), 'Date');
    aPreviousDate:=JSONText(TJSONObject(J), 'PreviousDate');
    aPreviousURL:=JSONText(TJSONObject(J), 'PreviousURL');
    aTimestamp:=JSONText(TJSONObject(J), 'Timestamp');
    aParsed:=0;
    for i:=0 to TJSONObject(JValutes).Count-1 do
    begin
      aCode:=TJSONObject(JValutes).Names[i];
      aCur:=StrToValuteCurrency(aCode);
      if aCur in [vcUnknown, vcRUB] then
        Continue;    // рубль — базовая валюта, его элемент создаёт TValuteList
      JItem:=TJSONObject(JValutes).Items[i];
      if not (JItem is TJSONObject) then
        Continue;
      aItem:=TValuteItem.Create;
      aItem.CharCode:=aCode;
      aItem.ID:=JSONText(TJSONObject(JItem), 'ID');
      aItem.NumCode:=JSONInt(TJSONObject(JItem), 'NumCode');    // строка с ведущими нулями
      aItem.Name:=JSONText(TJSONObject(JItem), 'Name');
      aItem.Nominal:=JSONInt(TJSONObject(JItem), 'Nominal');
      aItem.Value:=JSONFloat(TJSONObject(JItem), 'Value');
      aItem.Previous:=JSONFloat(TJSONObject(JItem), 'Previous');
      if HasRate(aItem) then
      begin
        aItems[Ord(aCur)].Free;    // Put не освобождает прежний объект
        aItems[Ord(aCur)]:=aItem;
        Inc(aParsed);
      end
      else
        aItem.Free;    // запись без курса — как отсутствующая: нули в кэш не пишем
    end;
    if aParsed=0 then
      raise ECurrencyRateLoadError.Create(SNoValutes);
  finally
    J.Free;
  end;
end;

{ TValuteList }

function TValuteList.GetValutes(Index: TValuteCurrency): TValuteItem;
var
  aIndex: Integer;
begin
  if Index=vcRUB then
    Exit(GetRUB);
  aIndex:=Ord(Index);
  Lock;
  try
    if not Assigned(FValuteItems[aIndex]) then
      FValuteItems[aIndex]:=TValuteItem.Create;
    Result:=FValuteItems[aIndex];
  finally
    Unlock;
  end;
end;

function TValuteList.GetRUB: TValuteItem;
begin
  Lock;
  try
    if not Assigned(FValuteItems[Ord(vcRUB)]) then
    begin
      FValuteItems[Ord(vcRUB)]:=TValuteItem.Create;
      with FValuteItems[Ord(vcRUB)] do
      begin
        ID:='R00000';    // Какой правильный ID для рубля?
        NumCode:=643;
        CharCode:='RUB';
        Nominal:=1;
        Name:='Российский рубль';
        Value:=1;
        Previous:=1;
      end;
    end;
    Result:=FValuteItems[Ord(vcRUB)];
  finally
    Unlock;
  end;
end;

constructor TValuteList.Create;
begin
  InitCriticalSection(FLock);
  FValuteItems:=TValuteItemList.Create(True);
  FValuteItems.Count:=ord(High(TValuteCurrency)) + 1;
end;

destructor TValuteList.Destroy;
begin
  FValuteItems.Free;
  DoneCriticalSection(FLock);
  inherited Destroy;
end;

procedure TValuteList.Lock;
begin
  EnterCriticalSection(FLock);
end;

procedure TValuteList.Unlock;
begin
  LeaveCriticalSection(FLock);
end;

{ TDailyValutes }

constructor TDailyValutes.Create;
begin
  InitCriticalSection(FUpdateLock);
  FValute:=TValuteList.Create;
end;

destructor TDailyValutes.Destroy;
begin
  FValute.Free;
  DoneCriticalSection(FUpdateLock);
  inherited Destroy;
end;

function TDailyValutes.Fetch(const AURL: String; AHeaders: TStrings): String;
begin
  if Assigned(FLoader) then
    Result:=FLoader(AURL, AHeaders)
  else
    Result:=HTTPResponseLoader(AURL, AHeaders);
end;

function TDailyValutes.CurrentTime: TDateTime;
begin
  if Assigned(FClock) then
    Result:=FClock()
  else
    Result:=Now;
end;

function TDailyValutes.GetLastUpdate: TDateTime;
begin
  FValute.Lock;
  try
    Result:=FLastUpdate;
  finally
    FValute.Unlock;
  end;
end;

function TDailyValutes.IsRelevant: Boolean;
begin
  FValute.Lock;
  try
    Result:=CurrentTime-FLastUpdate<CBR_TTL;  // Меньше 4 часов
  finally
    FValute.Unlock;
  end;
end;

procedure TDailyValutes.CheckRelevance;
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

procedure TDailyValutes.UpdateData;
begin
  EnterCriticalSection(FUpdateLock);
  try
    LoadData;
  finally
    LeaveCriticalSection(FUpdateLock);
  end;
end;

{ Загружает и разбирает ответ, затем под секцией заменяет значения: пока замена не
  произошла, читаются прежние данные. Сбой — ECurrencyRateLoadError, кэш не тронут. }
procedure TDailyValutes.LoadData;
var
  aJSON, aDate, aPreviousDate, aPreviousURL, aTimestamp: String;
  aItems: TValuteItemList;
  aItem, aBlank: TValuteItem;
  aCur: TValuteCurrency;
  aNow: TDateTime;
begin
  try
    aJSON:=Fetch(CBR_ENDPOINT, nil);
  except
    on E: ECurrencyRateError do
      raise;
    on E: Exception do
      raise ECurrencyRateLoadError.Create(SLoadFailed+E.ClassName+': '+E.Message);
  end;
  aItems:=TValuteItemList.Create(True);
  aItems.Count:=ord(High(TValuteCurrency)) + 1;
  aBlank:=TValuteItem.Create;
  try
    try
      ParseCBRResponse(aJSON, aItems, aDate, aPreviousDate, aPreviousURL, aTimestamp);
    except
      on E: ECurrencyRateError do
        raise;
      on E: Exception do
        raise ECurrencyRateLoadError.Create(SLoadFailed+E.Message);
    end;
    aNow:=CurrentTime;
    FValute.Lock;
    try
      for aCur:=Succ(vcRUB) to High(TValuteCurrency) do
      begin
        aItem:=aItems[Ord(aCur)];
        if Assigned(aItem) then
          CopyValute(FValute.Valutes[aCur], aItem)
        else
          CopyValute(FValute.Valutes[aCur], aBlank);    // валюты нет в ответе
      end;
      FDate:=aDate;
      FPreviousDate:=aPreviousDate;
      FPreviousURL:=aPreviousURL;
      FTimeStamp:=aTimestamp;
      FLastUpdate:=aNow;
    finally
      FValute.Unlock;
    end;
  finally
    aBlank.Free;
    aItems.Free;
  end;
end;

function TDailyValutes.CalcRate(InCurrency, OutCurrency: TValuteCurrency): Double;
var
  aValIn, aValOut: TValuteItem;
  aRubleValue: Double;
begin
  // Под секцией убедиться, что обе валюты загружены: иначе было деление 0/0 —
  // NaN либо EInvalidOp, в зависимости от платформы.
  FValute.Lock;
  try
    if (InCurrency=vcUnknown) or not HasRate(FValute.Valutes[InCurrency]) then
      raise ECurrencyRateUnavailable.CreateFmt(SRateUnavailable, [ValuteName(InCurrency)]);
    if (OutCurrency=vcUnknown) or not HasRate(FValute.Valutes[OutCurrency]) then
      raise ECurrencyRateUnavailable.CreateFmt(SRateUnavailable, [ValuteName(OutCurrency)]);
    aValIn:=FValute.Valutes[InCurrency];
    aValOut:=FValute.Valutes[OutCurrency];
    aRubleValue:=aValIn.Value/aValIn.Nominal;
    Result:=aRubleValue/aValOut.Value*aValOut.Nominal;
  finally
    FValute.Unlock;
  end;
end;

initialization
  InitCriticalSection(CriticalSectionCBR);
  _CBRDailyValutes:=TDailyValutes.Create;

finalization
  _CBRDailyValutes.Free;
  DoneCriticalSection(CriticalSectionCBR);

end.


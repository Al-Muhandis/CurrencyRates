# CurrencyRates

Currency rates wrappers for Free Pascal:

- `cbrvalutes.pas` — daily valutes of the Central Bank of the Russian
  Federation, fetched from the [cbr-xml-daily.ru](https://cbr-xml-daily.ru/)
  mirror of the official CBR feed.
- `cryptocompare.pas` — crypto coin rates via the CryptoCompare.com
  `pricemulti` endpoint.

Both units share a typed error contract (`currencyratesbase.pas`), an
injectable loader and clock, thread-safe instances and an in-memory cache.
The library needs only the FCL — no LCL and no LazUtils.

## Requirements

- **FPC 3.2.2** (tested with Lazarus 4.x). Nothing version-specific above 3.0
  is used, but only 3.2.2 is actually tested.
- **OpenSSL 1.1.x (or 1.0.x) at runtime** for HTTPS. FPC 3.2.2 cannot use
  OpenSSL 3:
  - Windows: `libssl-1_1-x64.dll` and `libcrypto-1_1-x64.dll` next to the
    executable;
  - Linux: `libssl.so.1.1` (e.g. from a Debian bullseye `libssl1.1` package).
  Without it every request fails with `ECurrencyRateLoadError: ... Could not
  initialize OpenSSL library`.
- A CryptoCompare API key for `cryptocompare.pas` (a free key is enough).

## Installation

- **Online Package Manager** (recommended): install *CurrencyRates* from the
  Lazarus OPM; the `currencyrates_rt` package lands in your project with one
  `RequiredPackages` entry.
- **From source**: open `currencyrates_rt.lpk` in the Lazarus IDE, choose
  *Use this package* (or add `currencyrates_rt` to the project's required
  packages). For command-line builds register it once:
  `lazbuild --add-package-link currencyrates_rt.lpk`.
- **Plain unit path**: the three units live in the repository root, so adding
  the directory to the project's unit search path keeps working too.

## Usage

```pascal
uses
  currencyratesbase, cbrvalutes, cryptocompare;

var
  Rate, BtcUsd: Double;
begin
  // Central Bank of Russia (no key needed)
  _CBRDailyValutes.CheckRelevance;            // loads or refreshes the cache
  Rate := _CBRDailyValutes.CalcRate(vcUSD, vcEUR);
  WriteLn(_CBRDailyValutes.Date, ': USD=', _CBRDailyValutes.Valute.USD.Value:0:4);

  // CryptoCompare (needs a key)
  _CryptoCompare.APIKey := 'your-api-key';
  _CryptoCompare.CheckRelevance;
  BtcUsd := _CryptoCompare.CryptoCompare['BTC', 'USD'];
end.
```

`TDailyValutes` and `TCryptoCompare` are also usable as normal classes; the
`_CBRDailyValutes` / `_CryptoCompare` globals are created in the unit
initialization. Codes for `CryptoCompare[In, Out]` are case-insensitive;
identical codes return 1 without touching the network.

### Cache

- `CheckRelevance` refreshes the data only when the cache is stale; CBR is
  cached for **4 hours**, CryptoCompare for **30 minutes**.
- `CalcRate` never refreshes the cache itself. `CryptoCompare[...]` and
  `JSONReply` refresh a stale cache first (they call `CheckRelevance`): a
  lookup can hit the network, needs the API key to be set, and raises
  `ECurrencyRateLoadError` when the source fails. `UpdateData` forces a
  refresh.
- A failed refresh raises `ECurrencyRateLoadError` and leaves the previous
  data and `LastUpdate` intact; the next `CheckRelevance` tries again.
- `LastUpdate` (0 = no data yet) tells when the current data was fetched; the
  `Clock` property can move it for testing.

### Injection points

`Loader` and `Clock` (on both classes) replace the HTTP loader and the clock —
`nil` means the defaults. This is what makes the test suite offline and
deterministic. `JSONReply` exposes the raw CryptoCompare response; it stays
valid until the next refresh. `TValuteList.Lock/Unlock` guard the valute data.

### Error contract

Both units raise descendants of `ECurrencyRateError` instead of returning
zeros or swallowing failures:

| Exception | Meaning |
|---|---|
| `ECurrencyRateLoadError` | The source did not answer or the answer is unusable: network failure, HTTP error (the message carries the status and body), empty or broken body, API error, missing API key. |
| `ECurrencyRateUnavailable` | No rate for the requested currency: not loaded yet, or the pair is not served by the source. |

```pascal
try
  Rate := _CryptoCompare.CryptoCompare['BTC', 'GBP'];
except
  on E: ECurrencyRateUnavailable do
    WriteLn('no rate: ', E.Message);   // CryptoCompare: no rate for BTC/GBP
  on E: ECurrencyRateError do
    WriteLn('load failed: ', E.Message);
end;
```

### Recognized currency names

`StrToValuteCurrency` maps names (latin and Cyrillic, any case), currency
symbols and ISO codes to `TValuteCurrency`; unknown input gives `vcUnknown`.
Recognized keywords: `руб/рубль/рублей/рубля/рубли/rub/rubles`, `₽`,
`доллар/долларов/usd/dollar/dollars`, `$`, `евро/eur/euro`, `€`,
`фунт/gbp`, `£`, `тенге/kzt`, `₸`, `лира/лир/try`, `иена/иен/jpy`, `¥`,
`юань/юаней/юани/cny/rmb`, `元`, `сомони/сомани/tjs`, `сум/uzs`,
`гривна/гривны/гривен/uah`, `₴`, `сом/сомов/сома/kgs`, `hkd`. Cyrillic input
in the system code page (e.g. CP1251 from Win32 APIs) is converted once and
recognized as well.

### Thread safety

Data updates, lookups and the cache state are guarded by per-instance
critical sections: one refresh runs at a time, reads see either the previous
or the next data set, never a half-updated one. The old global
`CriticalSectionCBR` variable is kept for compatibility but is no longer used.

### Notes

- The CryptoCompare `pricemulti` request still asks for `TON`, but the source
  no longer returns it: `CryptoCompare['TON', 'USD']` raises
  `ECurrencyRateUnavailable`.
- The CBR feed comes from the cbr-xml-daily.ru mirror, not from cbr.ru itself;
  its format changed before (NumCode became a string), the parser accepts both.

## Tests

`tests/CurrencyRatesTests.lpi` is a console FPCUnit project; the suite is
offline and deterministic (fixture responses in `tests/fixtures`, fake loader
and clock), 56 tests plus live-endpoint tests that run only with
`CURRENCYRATES_LIVE=1` set (CryptoCompare also needs `CRYPTOCOMPARE_API_KEY`).

```sh
lazbuild tests/CurrencyRatesTests.lpi
tests/CurrencyRatesTests -a --format=plain
```

## Example programs

- `example/CryptoCompareExample.lpi` — LCL GUI example.
- `example/console/currencyrates_demo.lpi` — console demo used by CI and the
  README; prints live CBR rates and, with the environment key set, crypto
  rates, and shows the error contract in action.

## CI

GitHub Actions (`.github/workflows/ci.yml`): every push and pull request
builds the package, the tests and the examples on Linux and Windows and runs
the suite; a monthly job checks the live endpoints (OpenSSL 1.1 is unpacked
from a Debian bullseye package for it).

## License

MIT — see [LICENSE](LICENSE).

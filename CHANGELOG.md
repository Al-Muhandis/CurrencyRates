# Changelog

All notable changes to this project are documented here. The format follows
[Keep a Changelog](https://keepachangelog.com/) loosely; the project has no
released versions before 1.0.0 (no tags since 2021).

## 1.0.0 - 2026-12-05

### Added

- `currencyratesbase.pas` — the shared base unit, required by both API units:
  the exception hierarchy (`ECurrencyRateError`, `ECurrencyRateLoadError`,
  `ECurrencyRateUnavailable`), the default HTTP loader (timeouts, custom
  request headers, error bodies surfaced with the status; it links
  `opensslsockets` once for the whole library, which is what makes HTTPS work
  on FPC 3.2.2), and the `TResponseLoader` / `TClock` types.
- Injectable loader and clock on both classes: `Loader` and `Clock`
  properties (`nil` — the defaults) and `LastUpdate` (0 — no data yet).
- `TValuteList.Lock/Unlock` to read valute data under the same section the
  updates use.
- `TCryptoCompare.JSONReply` — the parsed raw response of the last refresh;
  valid until the next refresh.
- A runtime package `currencyrates_rt.lpk` (FCL-only) for one-entry
  `RequiredPackages` consumption and the Online Package Manager, with OPM
  release automation.
- A deterministic FPCUnit suite (`tests/`) with fixture responses, thread
  stress tests and live-endpoint tests gated by `CURRENCYRATES_LIVE=1`; CI
  builds the package, tests and examples on Linux and Windows and runs the
  suite on every push and pull request, with a monthly live-API job.

### Changed

- **BREAKING**: failures raise typed errors instead of being swallowed.
  `CheckRelevance`/`UpdateData` raise `ECurrencyRateLoadError` (the message
  carries the cause, e.g. `EInOutError: ...` or `HTTP 401: <body>`);
  `CalcRate` and `CryptoCompare[...]` raise `ECurrencyRateUnavailable` for
  missing data instead of returning NaN, 0 or an empty item. Callers that
  relied on silent zeros must catch `ECurrencyRateError`.
- **BREAKING**: `UpdateData` without an API key raises
  `ECurrencyRateLoadError: CryptoCompare API: no API key specified` instead
  of a bare `Exception`.
- **BREAKING**: a valute that disappears from a CBR response is reset; rates
  against it raise `ECurrencyRateUnavailable` instead of keeping the stale
  value.
- The CryptoCompare API key is sent as the `authorization: Apikey <key>`
  header; the source ignores the `apikey` URL parameter.
- Fractional crypto prices are kept: rates are `Double` now (they were
  truncated through the `Integer` overload and a `QWord` variable).
- CBR valute names match on any system code page: case folding works on
  UTF-8 bytes directly, and non-UTF-8 input (e.g. CP1251 from Win32 APIs)
  is converted once — Cyrillic names resolve on Windows again.
- Synchronization is per-instance; one refresh runs at a time and reads go
  under the same lock as the data swap. The global `CriticalSectionCBR` is
  still created for compatibility but is unused.
- Failed refreshes keep the previous data and `LastUpdate` untouched; the
  next `CheckRelevance` retries.
- The default loader has connect/read timeouts (15 s / 30 s) instead of
  reading forever.

### Fixed

- HTTPS loads again on FPC 3.2.2: since that release `sslsockets` no longer
  pulls in `opensslsockets` by itself, so every request died with
  `ESSLSocketError: No SSL Socket support compiled in` and the failure was
  swallowed down to silent zeros.
- A non-JSON CryptoCompare response no longer leaves the parsed object nil
  for the next 30 minutes (every lookup crashed with an access violation).
- CryptoCompare API errors that arrive with HTTP 200
  (`{"Err":{"message":...}}` or the legacy `{"Response":"Error",...}`) are
  surfaced as `ECurrencyRateLoadError` with the source's own text.
- The LCL example builds through the package; the console
  `currencyrates_demo` covers the CI/README path.

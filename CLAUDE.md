# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Overview

F# web portal for managing stock screener results (scraped from Finviz) and tracking industry/sector/country trends. Backed by PostgreSQL (schema in `db.sql`). Solution file: `reports.sln`.

## Commands

```
dotnet build reports.sln

# Web app (needs SSR_CONNECTIONSTRING env var; Postgres schema from db.sql)
dotnet run --project src\StockScreenerReports.Web\StockScreenerReports.Web.fsproj

# Console job runner: first arg is a config.json path (see config/config.json, just {"dbConnectionString": ...})
dotnet run --project src\StockScreenerReports.Console config\config.json --screeners
#   other flags: --industry-sma-breakdowns, --sequences-migration, --cycles-migration, --test-reports

# Tests (xunit + FsUnit)
dotnet test tests\tests.fsproj
dotnet test tests\tests.fsproj --filter "FullyQualifiedName~UtilsTests"
dotnet test tests\tests.fsproj --filter "DisplayName~Getting stock works"
```

- `StorageTests` / `ReportTests` hit a **real Postgres database**. The connection string comes from the `SSR_CONNECTIONSTRING` env var, or falls back to a `SSR_CONNECTIONSTRING_secret.txt` file four directories above the test bin folder (see `SecretsHelper` in `tests/StorageTests.fs`). Without it these tests fail; other test files are pure.
- Setting `SSR_SKIPBACKGROUNDJOBS=true` stops the web app from registering the Hangfire recurring job (useful for local dev).
- Deployment: pushing a `v*` tag triggers `.github/workflows/release.yml`, which builds the `Dockerfile` (linux-musl, publishes only the Web project) and pushes to a DigitalOcean registry. `release_prod.ps1` / `release_digitalocean.ps1` are the local release scripts.

## Architecture

Project dependency flow: `Core` ← `Clients`, `Storage` ← `Web` ← `Console`. F# compile order matters: files are listed explicitly in each `.fsproj`, so **new files must be added to the `<Compile>` list in the right position** (e.g. new web handlers go in `StockScreenerReports.Web.fsproj` before `Router.fs`).

- **Core** – domain types and pure logic, no I/O. `Types.fs` holds all domain types plus `ReportsConfig` (static config: trading-day/holiday calendar, date ranges, feature flags like `sequenceAlertsEnabled`, country filtering). `IndustryTrendsCalculator` (trends, sequences, market cycles), `IndustryAlertGenerator`, `MarketCycleScoring`.
- **Clients** – scrapers for external data: `FinvizClient`/`FinvizParsing` (screener results, earnings, SMA above/below counts per industry/country) and `StockAnalysisClient` (corporate actions). HTML parsing via HtmlAgilityPack; parsing is covered by tests with fixtures in `tests/fixtures/`.
- **Storage** – `Storage.fs` (writes and entity lookups) and `Reports.fs` (read-side queries for dashboards), both using Npgsql.FSharp. Each exposes `configureConnectionString` that must be called at startup (Web `Program.fs` and Console `Program.fs` both do this). See `CONNECTION_IMPROVEMENTS.md` for the batching / avoid-N+1-connections conventions applied here.
- **Web** – Giraffe + Giraffe.ViewEngine server-rendered app. `Router.fs` maps routes (URLs defined centrally in `Shared/Links.fs`) to `Handlers/*.fs`; `Shared/Views.fs` and `Shared/Charts.fs` (XPlot.Plotly) hold common rendering. Static assets live in `WebRoot/`. Authentication is currently disabled in `Router.requiresAuthentication` (it always passes through).
- **Services.fs** (in Web) – the job orchestration layer. `Services.FullRun()` runs Screeners → Earnings → Trends → Countries → CorporateActions → Alerts in sequence, with each step gated by `runIfTradingDay` and recording its outcome via `Storage.saveJobStatus`. Hangfire (in-memory storage) schedules `fullrun` daily at 17:00 Eastern from `Web/Program.fs`; individual jobs can also be triggered via `Handlers/Jobs.fs`. The Console project reuses the same `Services` class for CLI-triggered runs, so scheduled and manual runs share code.

### Things that are easy to trip over

- **Time**: all "now" values go through `TimeFunctions.nowFunc` (`ReportsConfig.now()`), which the Web app overrides to US Eastern time to match market hours. Use it (not `DateTime.Now`/`UtcNow`) for run dates.
- **Trading holidays are hard-coded** in `ReportsConfig.getTradingHolidays()` in `Core/Types.fs`. `isTradingDay` deliberately throws if no holiday is configured after the given date, so the list must be extended each year or jobs will fail.
- **Industry trend data** is derived from daily SMA (20/50/200) above/below breakdowns per industry; trends, sequences and market cycles are all computed from those stored breakdowns (`TrendsRun`), and the Console `--*-migration` flags backfill them from history.
- `Console` references the `Web` project (to reuse `Services`), so Web changes affect it.

### General Code Guidance

- DO NOT WRITE comments unless the code you are generating needs comments explaining how it works because of some gotcha or complication. It shouldn't be necessary if property variable and function names are chosen and everything is kept simple and to the point
- KISS should be a driving principle for the codebase. In general I prefer DRY, however, do not go crazy with overuse. 
- I do like F# modules with functions that are easy to test and follow single responsibility principle.
- I do like railway oriented programming constructs and concepts, Results, options, and discriminate unions.
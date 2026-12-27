module StockScreenerReports.Console.DoubledTickerMigration

open System
open StockScreenerReports.Core
open StockScreenerReports.Storage

type TickerFix =
    | Merge of source:Stock * target:Stock
    | Rename of source:Stock * newTicker:StockTicker.T
    | SkipDifferentCompany of source:Stock * other:Stock
    | SkipNoMatch of source:Stock * newTicker:StockTicker.T

let correctedTicker (ticker:StockTicker.T) =
    ticker |> StockTicker.value |> _.Substring(1) |> StockTicker.create

let isWithinWindow (since:DateTime) (until:DateTime) firstResultDate lastResultDate =
    match firstResultDate, lastResultDate with
    | Some first, Some last -> first >= since && last <= until
    | _ -> false

let planFix window (existingByTicker:Map<StockTicker.T, Stock>) (stock:Stock, firstResultDate, lastResultDate) =
    let newTicker = correctedTicker stock.ticker
    match existingByTicker |> Map.tryFind newTicker, window with
    | Some other, _ when Utils.isSameCompany stock.company other.company -> Merge (stock, other)
    | Some other, _ -> SkipDifferentCompany (stock, other)
    | None, Some (since, until) when isWithinWindow since until firstResultDate lastResultDate -> Rename (stock, newTicker)
    | None, _ -> SkipNoMatch (stock, newTicker)

let private formatDate (date:DateTime option) =
    date |> Option.map _.ToString("yyyy-MM-dd") |> Option.defaultValue "none"

let private describe fix =
    let label (stock:Stock) = $"{StockTicker.value stock.ticker} ({stock.company})"
    match fix with
    | Merge (source, target) -> $"MERGE  {label source} into {label target}"
    | Rename (source, newTicker) -> $"RENAME {label source} to {StockTicker.value newTicker}"
    | SkipDifferentCompany (source, other) -> $"SKIP   {label source}, {label other} is a different company"
    | SkipNoMatch (source, newTicker) -> $"SKIP   {label source}, no {StockTicker.value newTicker} stock exists and it is outside the --since/--until window"

let private apply fix =
    match fix with
    | Merge (source, target) -> Storage.mergeStockInto target source |> ignore
    | Rename (source, newTicker) -> Storage.renameStockTickerWithEarnings source newTicker |> ignore
    | SkipDifferentCompany _ | SkipNoMatch _ -> ()

let run window shouldApply =
    let candidates = Storage.getStocksWithDoubledFirstLetterAndResultDates()

    let existingByTicker =
        candidates
        |> List.map (fun (stock, _, _) -> stock.ticker |> correctedTicker |> StockTicker.value)
        |> Storage.getStockByTickers
        |> List.map (fun stock -> stock.ticker, stock)
        |> Map.ofList

    Console.WriteLine($"Found {candidates.Length} stocks whose ticker starts with a doubled letter:")

    let fixes =
        candidates
        |> List.map (fun ((_, first, last) as candidate) ->
            let fix = planFix window existingByTicker candidate
            Console.WriteLine($"  {formatDate first} -> {formatDate last}  {describe fix}")
            fix
        )

    match shouldApply with
    | false -> Console.WriteLine("Dry run only, pass --apply to execute")
    | true ->
        fixes
        |> List.filter (function Merge _ | Rename _ -> true | _ -> false)
        |> List.iter (fun fix ->
            apply fix
            Console.WriteLine($"Applied: {describe fix}")
        )

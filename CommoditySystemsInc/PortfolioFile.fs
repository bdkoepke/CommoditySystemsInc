namespace CommoditySystemsInc

open System
open System.IO
open System.Text
open FParsec
open Microsoft.FSharp.Quotations
open Microsoft.FSharp.Quotations.Patterns

/// http://ua2.csidata.com/custserv/onlinehelp/HowToGuide/UaOleApi.htm
module PortfolioFile =
    module Parsers =
        let pentry<'a, 'u> (parser: Parser<'a, 'u>) (name: string) =
            spaces >>. parser .>> skipChar ' ' .>> skipString name <?> name

        let penumL<'T, 'u when 'T: enum<int>> (label: string) : Parser<'T, 'u> =
            pint32
            >>= fun v ->
                (if Enum.IsDefined(typeof<'T>, v) then
                     preturn (enum<'T> v)
                 else
                     fail "invalid")
                <?> label

        let pbool<'u> =
            pint32
            >>= (function
            | 0 -> preturn false
            | 1 -> preturn true
            | x -> fail $"Invalid bool {x}")

        let anyQuotedString<'u> =
            between (pchar '"') (pchar '"') (manyChars (satisfy ((<>) '"')))

        let penumEntry<'T, 'u when 'T: enum<int>> label = pentry (penumL<'T, 'u> label) label

        let plist<'u, 'v> (parse: Parser<'u, 'v>) =
            between (pchar '"') (pchar '"') (many (notFollowedBy (pchar '"') >>. parse))

        let pdateOnlyOption<'u> =
            pint32
            |>> (fun x ->
                if x = -1 then
                    None
                else
                    let year = x / 10000
                    let month = (x % 10000) / 100
                    let day = x % 100
                    Some(DateOnly(year, month, day)))

    module Writers =
        module Primitives =
            let inline wentity name value = $"{value} {name}"

            let inline wenum (e: 'T when 'T: enum<int>) = (int e).ToString()

            let inline wbool b = if b then "1" else "0"

            let inline wquoted s = "\"" + s + "\""

            let inline wlist (toEntityPart: 'a -> string) (items: 'a list) =
                items |> List.map toEntityPart |> String.concat "" |> wquoted

            let inline wdateOnlyOption (d: DateOnly option) =
                match d with
                | Some d -> d.ToString("yyyyMMdd")
                | None -> "-1"

        let rec getValue (e: Expr) =
            match e with
            | Value(v, _) -> v
            | PropertyGet(Some instanceExpr, pi, []) ->
                let instance = getValue instanceExpr
                pi.GetValue(instance)
            | PropertyGet(None, pi, []) -> pi.GetValue(null)
            | _ -> failwithf $"Unsupported expression for value extraction: %A{e}"

        let rec getName (e: Expr) =
            match e with
            | PropertyGet(_, pi, []) -> pi.Name
            | _ -> failwithf $"Unsupported expression for name extraction: %A{e}"

        let inline wentity (q: Expr<'a>) (f: 'a -> string) =
            let name = getName q
            let value = getValue q :?> 'a
            Primitives.wentity name (f value)

        let inline woption (q: Expr<'T option>) (f: 'T -> string) =
            let name = getName q

            match getValue q :?> 'T option with
            | Some item -> Primitives.wentity name (f item) |> Some
            | None -> None

        let inline wbool (q: Expr<bool>) = wentity q Primitives.wbool
        let inline wquoted (q: Expr<string>) = wentity q Primitives.wquoted
        let inline wenum (q: Expr<'T>) = wentity q Primitives.wenum
        let inline wint (q: Expr<int>) = wentity q string
        let inline wdateOnlyOption (q: Expr<DateOnly option>) = wentity q Primitives.wdateOnlyOption

        let inline wenumL name value =
            Primitives.wentity name (Primitives.wenum value)

        let inline woptionL name opt f =
            opt |> Option.map (Primitives.wentity name << f)

    module Portfolio =
        module AggregateAs =
            /// When making weekly, monthly, quarterly, or annual Documents,
            /// how are these fields to be treated.
            type Aggregate =
                | Largest = 0
                | Smallest = 1
                | Average = 2
                | Last = 3
                | Total = 4

            type AggregateCash =
                | Largest = 0
                | Smallest = 1
                | Average = 2
                | Last = 3

        type AggregateAs =
            { Volume: AggregateAs.Aggregate
              OpenInterest: AggregateAs.Aggregate
              Cash: AggregateAs.AggregateCash }

            static member Parse: Parser<AggregateAs, 'u> =
                pipe3
                    (Parsers.penumEntry<AggregateAs.Aggregate, 'u> "AggregateVolAs")
                    (Parsers.penumEntry<AggregateAs.Aggregate, 'u> "AggregateOiAs")
                    (Parsers.penumEntry<AggregateAs.AggregateCash, 'u> "AggregateCashAs")
                    (fun vol oi cash ->
                        { Volume = vol
                          OpenInterest = oi
                          Cash = cash })

        type DayOfWeek =
            | Sunday = 1
            | Monday = 2
            | Tuesday = 3
            | Wednesday = 4
            | Thursday = 5
            | Friday = 6
            | Saturday = 7

        type AdjustmentMethod =
            | LeaveAlone = 0
            | CompromiseHighLow = 1
            | CompromiseClose = 2

        /// Specifies how to handle directory overflow situations for the
        /// CSIM, MS Format, and CSI format directories.
        type CascadeMethod =
            | Depth = 0
            | Width = 1
            | Continue = 2

        type VendorAssociation =
            | VantagePoint5
            | VantagePoint6
            | VantagePointX
            | StockMarketMagic
            | OneDayAtATimeContinuous
            | OneDayAtATimeFutures
            | OneDayAtATimeStock
            | NaturalOrder
            | OmniTraderFutures
            | OmniTraderStock

            static member ParseL(label: string) : Parser<VendorAssociation, 'u> =
                choice
                    [ pstring "vantpnt5" >>% VantagePoint5
                      pstring "vantpnt6" >>% VantagePoint6
                      pstring "vantpntx" >>% VantagePointX
                      pstring "smm" >>% StockMarketMagic
                      pstring "odatcts" >>% OneDayAtATimeContinuous
                      pstring "odatfut" >>% OneDayAtATimeFutures
                      pstring "odatstk" >>% OneDayAtATimeStock
                      pstring "natorder" >>% NaturalOrder
                      pstring "omnifut" >>% OmniTraderFutures
                      pstring "omnistk" >>% OmniTraderStock ]
                <?> label

            member this.ToPortfolio =
                match this with
                | NaturalOrder -> "natorder"
                | VantagePoint5 -> "vantpnt5"
                | VantagePoint6 -> "vantpnt6"
                | VantagePointX -> "vantpntx"
                | StockMarketMagic -> "smm"
                | OneDayAtATimeContinuous -> "odatcts"
                | OneDayAtATimeFutures -> "odatfut"
                | OneDayAtATimeStock -> "odatstk"
                | OmniTraderFutures -> "omnifut"
                | OmniTraderStock -> "omnistk"

        type FileName =
            | Symbol
            | Exchange
            | Name
            | CsiNumber
            | Period
            | Rank
            | Sector
            | Industry
            | Century
            | Year
            | DeliveryMonthNumber
            | DeliveryMonthLetter
            | Strike
            | Fixed12CharSymbol
            | MetaStockShortName
            | Separator
            | Extension

            static member ParseL<'u>(label: string) : Parser<FileName, 'u> =
                anyChar
                >>= fun c ->
                    match c with
                    | 'S' -> preturn Symbol
                    | 'E' -> preturn Exchange
                    | 'Z' -> preturn Name
                    | '#' -> preturn CsiNumber
                    | 'P' -> preturn Period
                    | 'R' -> preturn Rank
                    | 's' -> preturn Sector
                    | 'y' -> preturn Industry
                    | 'C' -> preturn Century
                    | 'Y' -> preturn Year
                    | 'N' -> preturn DeliveryMonthNumber
                    | 'A' -> preturn DeliveryMonthLetter
                    | 'K' -> preturn Strike
                    | 'F' -> preturn Fixed12CharSymbol
                    | 'M' -> preturn MetaStockShortName
                    | '_' -> preturn Separator
                    | '.' -> preturn Extension
                    | _ -> fail "invalid"
                    <?> label

            member this.ToPortfolio: char =
                match this with
                | Symbol -> 'S'
                | Exchange -> 'E'
                | Name -> 'Z'
                | CsiNumber -> '#'
                | Period -> 'P'
                | Rank -> 'R'
                | Sector -> 's'
                | Industry -> 'y'
                | Century -> 'C'
                | Year -> 'Y'
                | DeliveryMonthNumber -> 'N'
                | DeliveryMonthLetter -> 'A'
                | Strike -> 'K'
                | Fixed12CharSymbol -> 'F'
                | MetaStockShortName -> 'M'
                | Separator -> '_'
                | Extension -> '.'

        type ColumnMask =
            | Date
            | DeliveryNumber
            | DeliveryAbbrev
            | DeliveryCode
            | ExpirationDate
            | Symbol
            | CsiNumber
            | MarketName
            | Exchange
            | ContractSize
            | UnitsOfMeasure
            | PointValue
            | Open
            | High
            | Low
            | Close
            | UnadjustedClose
            | ElectronicLast
            | SplitAdjustedClose
            | SplitDivAdjustedClose
            | SpotPrice
            | CashPrice
            | PriceChange
            | PercentChange
            | UnadjustedPercentChange
            | ContractVolume
            | TotalVolume
            | UnadjustedVolume
            | ContractOpenInterest
            | TotalOpenInterest
            | UnadjustedOpenInterest
            | TradeStationOpenInterest
            | PutCallVolRatio
            | PutCallOIRatio
            | NearestContracts of int
            | ExpiredRolloutContract
            | AggregateHLDates
            | Sector
            | Industry
            | Category
            | IncludeIndicatorValues
            | MarketCapK
            | SharesOutK
            | PriceEarningsRatio
            | PriceEarningsGrowth
            | DividendPerShare
            | DividendGrowth
            | DividendYield
            | Dividends
            | Splits
            | DollarVolume

            member this.ToPortfolio: char =
                match this with
                | Date -> 'D'
                | DeliveryNumber -> 'N'
                | DeliveryAbbrev -> 'A'
                | DeliveryCode -> 'a'
                | ExpirationDate -> 'X'
                | Symbol -> 'S'
                | CsiNumber -> '#'
                | MarketName -> 'M'
                | Exchange -> 'E'
                | ContractSize -> 'Z'
                | UnitsOfMeasure -> '/'
                | PointValue -> 'P'
                | Open -> 'O'
                | High -> 'H'
                | Low -> 'L'
                | Close -> 'C'
                | UnadjustedClose -> 'U'
                | ElectronicLast -> 'e'
                | SplitAdjustedClose -> 'q'
                | SplitDivAdjustedClose -> 'Q'
                | SpotPrice -> '@'
                | CashPrice -> '$'
                | PriceChange -> '^'
                | PercentChange -> '%'
                | UnadjustedPercentChange -> '~'
                | ContractVolume -> 'v'
                | TotalVolume -> 'V'
                | UnadjustedVolume -> 'W'
                | ContractOpenInterest -> 'i'
                | TotalOpenInterest -> 'I'
                | UnadjustedOpenInterest -> 'j'
                | TradeStationOpenInterest -> 'p'
                | PutCallVolRatio -> 'r'
                | PutCallOIRatio -> 'R'
                | NearestContracts n -> n |> char
                | ExpiredRolloutContract -> 'x'
                | AggregateHLDates -> 'd'
                | Sector -> 's'
                | Industry -> 'y'
                | Category -> 'c'
                | IncludeIndicatorValues -> '*'
                | MarketCapK -> '0'
                | SharesOutK -> '1'
                | PriceEarningsRatio -> '2'
                | PriceEarningsGrowth -> '3'
                | DividendPerShare -> '4'
                | DividendGrowth -> '5'
                | DividendYield -> '6'
                | Dividends -> '7'
                | Splits -> '8'
                | DollarVolume -> '9'

            static member ParseL<'u>(label: string) : Parser<ColumnMask, 'u> =
                anyChar
                >>= fun c ->
                    match c with
                    | 'D' -> preturn Date
                    | 'N' -> preturn DeliveryNumber
                    | 'A' -> preturn DeliveryAbbrev
                    | 'a' -> preturn DeliveryCode
                    | 'X' -> preturn ExpirationDate
                    | 'S' -> preturn Symbol
                    | '#' -> preturn CsiNumber
                    | 'M' -> preturn MarketName
                    | 'E' -> preturn Exchange
                    | 'Z' -> preturn ContractSize
                    | '/' -> preturn UnitsOfMeasure
                    | 'P' -> preturn PointValue
                    | 'O' -> preturn Open
                    | 'H' -> preturn High
                    | 'L' -> preturn Low
                    | 'C' -> preturn Close
                    | 'U' -> preturn UnadjustedClose
                    | 'e' -> preturn ElectronicLast
                    | 'q' -> preturn SplitAdjustedClose
                    | 'Q' -> preturn SplitDivAdjustedClose
                    | '@' -> preturn SpotPrice
                    | '$' -> preturn CashPrice
                    | '^' -> preturn PriceChange
                    | '%' -> preturn PercentChange
                    | '~' -> preturn UnadjustedPercentChange
                    | 'v' -> preturn ContractVolume
                    | 'V' -> preturn TotalVolume
                    | 'W' -> preturn UnadjustedVolume
                    | 'i' -> preturn ContractOpenInterest
                    | 'I' -> preturn TotalOpenInterest
                    | 'j' -> preturn UnadjustedOpenInterest
                    | 'p' -> preturn TradeStationOpenInterest
                    | 'r' -> preturn PutCallVolRatio
                    | 'R' -> preturn PutCallOIRatio
                    | 'n' ->
                        pint32
                        >>= fun n ->
                            if 0 <= n && n <= 99 then
                                preturn (NearestContracts n)
                            else
                                fail "invalid"
                    | 'x' -> preturn ExpiredRolloutContract
                    | 'd' -> preturn AggregateHLDates
                    | 's' -> preturn Sector
                    | 'y' -> preturn Industry
                    | 'c' -> preturn Category
                    | '*' -> preturn IncludeIndicatorValues
                    | '0' -> preturn MarketCapK
                    | '1' -> preturn SharesOutK
                    | '2' -> preturn PriceEarningsRatio
                    | '3' -> preturn PriceEarningsGrowth
                    | '4' -> preturn DividendPerShare
                    | '5' -> preturn DividendGrowth
                    | '6' -> preturn DividendYield
                    | '7' -> preturn Dividends
                    | '8' -> preturn Splits
                    | '9' -> preturn DollarVolume
                    | _ -> fail "invalid"
                    <?> label

    open Parsers
    open Writers

    type Portfolio =
        {
            /// Identifying Name visible to Users
            Name: string
            /// Base directory used to store Documents.
            /// Preferably starting with "c:\ua\files" if "c:\ua\" is where UA is installed.
            Directory: string
            /// "True" to have all Back Adjust and Nth Nearest Futures result handled by the alternate back adjuster.
            /// See http://www.csidata.com/ua/backadj.htm for more information
            UseAlterBackAdjust: bool
            /// "True" if Nearest Futures Groups/Individual Futures Groups are supposed to delete the old contract when they
            /// roll.
            DeleteExpiringNFG: bool
            /// "True" if the Documents should have the Cash field computed.
            /// This slows processing, and is often unneeded.
            FillInCashPrice: bool
            /// "True" if Saturday data is desired.
            /// Most software cannot handle Saturday data.
            IncludeSaturdays: bool
            /// "True" to avoid negative series.
            /// Proportionally adjusting is usually a better choice.
            RaiseNegBackAdjustSeries: bool
            AggregateAs: Portfolio.AggregateAs
            /// "True" to have adjustments made for unit of contract specification changes.
            ApplyCommodityAdjustments: bool
            /// "True" to have stocks price and volume data adjusted for stock splits.
            ApplyStockSplitAdjustments: bool
            /// "True" to have stocks price data adjusted for stock dividends and capital gains.
            ApplyStockDividendAdjustments: bool
            /// "True" to have stock price dividends and capital gains adjusted proportionally rather than additively.
            /// Slows processing.
            PropStockAdjustments: bool
            /// "True" to have volume also adjusted proportionally for dividends and capital gains.
            /// Must have PropStockAdjustments True for this to have an affect.
            PropStockVolumeAdjustments: bool
            /// "True" to use the alternate character set for futures whose symbol is more than 2 characters.
            /// This feature has become about useless as almost all futures have had to be remapped to obscure 2 character
            /// symbols.
            Use2CharSymbol: bool
            /// "True" to see charts and output prices as decimal equivalents rather than in the traded units.
            Decimalize: bool
            /// When a series settles outside the daily range some software required the data to be "adjusted".
            CloseOutOfRangeAdjustmentMethod: Portfolio.AdjustmentMethod
            /// "True" to rounds prices to the nearest tradable unit.
            /// Adjusted data often doesn’t correspond to current contract specifications, and some software cannot handle
            /// that.
            ForceToTick: bool
            /// UseTradeableTick determines whether the settlement price should be rounded as per the exchange or the same
            /// way as the other prices.
            UseTradeableTick: bool
            /// "True" to have the high price (NAV+Load) replaced with the close price (NAV)
            CoverMutualFundHigh: bool
            /// "True" to have the first record of each Ascii Document contain the names of the columns.
            /// Very helpful to make your software robust.
            AsciiFilesHaveHeaderLine: bool
            /// "True" to have data record on Holidays.
            FileOutputIncludeHolidays: bool
            FileOutputIncludeWeekends: bool
            /// "True" to have the data record on the Holiday filled with the previous records' information.
            /// Requires "FileOutputIncludeHolidays"="True".
            /// "FileOutputTreatHolidayByCloseOnly" takes precedence over "FileOutputUsePreviousData".
            /// TODO: Merge these
            FileOutputUsePreviousData: bool
            /// "True" to have the data record on the Holiday filled with the previous records settlement prices only.
            /// Requires "FileOutputIncludeHolidays"= "True".
            /// "FileOutputTreatHolidayByCloseOnly" takes precedence over "FileOutputUsePreviousData".
            FileOutputTreatHolidayByCloseOnly: bool
            FileOutputUsePreviousWeekdayData: bool
            FileOutputTreatWeekendByCloseOnly: bool
            /// "True" to have the Symbol replaced with the MarketNumber
            /// in Ascii and Excel Documents.
            UseCsinumInsteadOfSymbolForStocks: bool
            /// "True" to have Ascii files padded with spaces to form columns.
            /// Not a good idea for robustness of your program.
            CsvFormColumns: bool
            CsvHasFinalLineFeed: bool
            /// Specifies which columns to include in Ascii and Excel output.
            /// See Portfolio -> Edit Portfolio for options.
            AsciiColumnMask: Portfolio.ColumnMask list
            /// Specifies what information is used to generate file names for Ascii and Excel output.
            /// See Portfolio -> Edit Portfolio for options.
            AsciiFileName: Portfolio.FileName list
            /// CSIM and MS Format data records have a Volume and an Open Interest field.
            /// Specify this attribute as "True" to use the contract values rather than the total values.
            CSIMFormatUseContractVOI: bool
            /// "True" if the limit for the number of CSI format files per directory should be raised to 999 from 120.
            /// Only very old software needs the directory to be limited to 120.
            CSIFormat999FilesPerDirectory: bool
            /// "True" if the records in CSI format should have the total volume/open interest values overwritten by the
            /// contract values.
            CSICopyContractVOIToTotal: bool
            /// "True" if the records in CSI format should have the contract volume/open interest values overwritten by the
            /// total values.
            CSICopyTotalVOIToContract: bool
            /// Specify the minimum number of empty data records you wish to have at the end of CSI format Documents.
            /// This is used by some analysis software which makes predictions/what-if scenarios.
            CSIFormatExtendedRecordCount: int
            /// "True" to have Ascii files end in "Prn" rather than "csv".
            /// Takes precedence to AsciiFilesEndInTxt.
            /// TOOD: Fix this
            AsciiFilesEndInPrn: bool
            /// "True" to have Ascii files end in "Txt" rather than "csv".
            /// Has no effect if AsciiFilesEndInPrn is "True".
            AsciiFilesEndInTxt: bool
            /// "True" to specify that the Document is to be written
            /// and kept uptodate.
            AutoUpdate: bool
            CSIMFormatCascadeMethod: Portfolio.CascadeMethod
            CSIFormatCascadeMethod: Portfolio.CascadeMethod
            /// "True" if weekly, monthly, quarterly, and annual Documents should end on the date of the last data available.
            /// For a weekly file generated after the close on Tuesday, the records would be Friday, Friday, …, Friday,
            /// Tuesday.
            /// If not "True", all records are on the same day of the week.
            /// Necessary for some software.
            /// TODO: Merge these two fields
            AggregateDateAsLastRecord: bool
            /// If "AggregateDateAsLastRecord" is not "True", then what day of the week should the aggregate data be assigned
            /// to.
            AggregateDayOfWeekAs: DayOfWeek
            /// "True" is decimal output Ascii/Excel files should be written with 8 decimal digits rather than the minimal
            /// number of digits to express the quantity.
            AsciiFile_DisplayDecimalsWithMaximalPrecision: bool
            /// "True" if the Total Volume and Open Interest are not needed.
            /// Speeds processing.
            SkipTotalVolumeAndTotalOpenInterest: bool
            /// Specifies what Charting Software the portfolio is associated with.
            VendorAssociation: option<Portfolio.VendorAssociation>
            MaximumFilledHolidayGapSize: int
            ReuseCSICSIMSlot: bool
            RaiseHighPriceByOneTickOnFlatDays: bool
            /// TODO: -1 is none
            CustomStartDate: DateOnly option
            CustomStopDate: DateOnly option
            /// TODO: investigate valid formats
            DateFormat: int
            /// TODO: same here
            DateFormatSeparator: int
            /// TODO: Discriminated union
            GenericContractNames: string
            /// TODO: -1 for none
            CustomYears: DateOnly option
            AsciiFile_UseQuotes: bool
            ApplySplitOnDateAfterReport: bool
            ApplyDividendOnDateAfterReport: bool
            ExcelFile_UseDateFormat: bool
            AutoCorrect: bool
            TransferFloorOpenToElectronic: bool
            ApplyCommodityAdjustmentsToUnadjustedClose: bool
            FractionalDelineator: int
            UseSymbolLinks: bool
            AggregateDateAsLastDayOfPeriod: bool
            CurrencySelection: int
            FillInLastPrice: bool
            IsActivePortfolio: bool
            UseCSIExtendedFilenames: bool
            ExcelFile_UseExpiryDateFormat: bool
            TradeStationCompatible: bool
            DeleteDroppedIndexFiles: bool
            UseSpotPrice: bool
            CSIMFormatAddContinuousDataSeriesName: bool
            IncludeSundays: bool
            ReverseOrderExportData: bool
            AppendAggregateFiles: bool
            CSI_CSIM_Metastock_HandleHolidayAs: int
            MultiplyVolumeLots: bool
            UseExchangeSymbol: bool
            ActivelyManageDaily: bool
            AggregateLastDateAsAvailable: bool
            SkipCashDyDm: bool
            UseStandardASCII: bool
            UseStockInfoFile: bool
            /// TODO: "" is none?
            InclusionList: option<string>
            /// TODO: "" is none?
            ExclusionList: option<string>
            FillInPutCallRatios: bool
            /// TODO: What is this?
            MinMetricHistoryID: int
            /// TODO: -1 is none
            CustomTradingDays: DateOnly option
            AsciiFilesHaveMarketSpecFile: bool
            AggregateDateAsLastTradingDayOfPeriod: bool
            AsciiFilesEndInTSV: bool
            UseUpperCaseExtension: bool
            RestrictSpecialStockColumns: bool
            SkipExcelCorrections: bool
            QuarterlyMonthsIndex: int
            SemiannualMonthsIndex: int
            YearlyMonthIndex: int
            Use3CharSymbol: bool
            AppendHolidayRecords: bool
            AsciiFilesHaveHeaderDescriptionLine: bool
            AsciiFilesHavePostProcessChar: bool
            ExcelFile_UseXLSX_Format: bool
        }

        static member Parse: Parser<Portfolio, 'u> =
            parse {
                do! spaces >>. skipString "newportnewportnewportnewportnewportnewport"
                let! name = pentry anyQuotedString "Name"
                let! directory = pentry anyQuotedString "Directory"
                let! useAlterBackAdjust = pentry pbool "UseAlterBackAdjust"
                let! deleteExpiringNGF = pentry pbool "DeleteExpiringNFG"
                let! fillInCashPrice = pentry pbool "FillInCashPrice"
                let! includeSaturdays = pentry pbool "IncludeSaturdays"
                let! raiseNegBackAdjustSeries = pentry pbool "RaiseNegBackAdjustSeries"
                let! aggregateAs = Portfolio.AggregateAs.Parse
                let! applyCommodityAdjustments = pentry pbool "ApplyCommodityAdjustments"
                let! applyStockSplitAdjustments = pentry pbool "ApplyStockSplitAdjustments"
                let! applyStockDividendAdjustments = pentry pbool "ApplyStockDividendAdjustments"
                let! propStockAdjustments = pentry pbool "PropStockAdjustments"
                let! propStockVolumeAdjustments = pentry pbool "PropStockVolumeAdjustments"
                let! use2CharSymbol = pentry pbool "Use2CharSymbol"
                let! decimalize = pentry pbool "Decimalize"

                let! closeOutOfRangeAdjustmentMethod =
                    pentry
                        (penumL<Portfolio.AdjustmentMethod, 'u> "CloseOutOfRangeAdjustmentMethod")
                        "CloseOutOfRangeAdjustmentMethod"

                let! forceToTick = pentry pbool "ForceToTick"
                let! useTradeableTick = pentry pbool "UseTradeableTick"
                let! coverMutualFundHigh = pentry pbool "CoverMutualFundHigh"
                let! asciiFilesHaveHeaderLine = pentry pbool "AsciiFilesHaveHeaderLine"
                let! fileOutputIncludeHolidays = pentry pbool "FileOutputIncludeHolidays"
                let! fileOutputUsePreviousData = pentry pbool "FileOutputUsePreviousData"
                let! fileOutputTreatHolidayByCloseOnly = pentry pbool "FileOutputTreatHolidayByCloseOnly"
                let! fileOutputIncludeWeekends = pentry pbool "FileOutputIncludeWeekends"
                let! fileOutputUsePreviousWeekdayData = pentry pbool "FileOutputUsePreviousWeekdayData"
                let! fileOutputTreatWeekendByCloseOnly = pentry pbool "FileOutputTreatWeekendByCloseOnly"
                let! useCsinumInsteadOfSymbolForStocks = pentry pbool "UseCsinumInsteadOfSymbolForStocks"
                let! csvFormColumns = pentry pbool "CsvFormColumns"
                let! csvHasFinalLineFeed = pentry pbool "CsvHasFinalLineFeed"
                let! asciiColumnMask = pentry (plist (Portfolio.ColumnMask.ParseL "ColumnMask")) "AsciiColumnMask"
                let! asciiFileName = pentry (plist (Portfolio.FileName.ParseL "FileName")) "AsciiFileName"
                let! csimFormatUseContractVOI = pentry pbool "CSIMFormatUseContractVOI"
                let! csiFormat999FilesPerDirectory = pentry pbool "CSIFormat999FilesPerDirectory"
                let! csiCopyContractVOIToTotal = pentry pbool "CSICopyContractVOIToTotal"
                let! csiCopyTotalVOIToContract = pentry pbool "CSICopyTotalVOIToContract"
                let! csiFormatExtendedRecordCount = pentry pint32 "CSIFormatExtendedRecordCount"
                let! asciiFilesEndInPrn = pentry pbool "AsciiFilesEndInPrn"
                let! asciiFilesEndInTxt = pentry pbool "AsciiFilesEndInTxt"
                let! autoUpdate = pentry pbool "AutoUpdate"

                let! csimFormatCascadeMethod =
                    pentry (penumL<Portfolio.CascadeMethod, 'u> "CSIMFormatCascadeMethod") "CSIMFormatCascadeMethod"

                let! csiFormatCascadeMethod =
                    pentry (penumL<Portfolio.CascadeMethod, 'u> "CSIFormatCascadeMethod") "CSIFormatCascadeMethod"

                let! aggregateDateAsLastRecord = pentry pbool "AggregateDateAsLastRecord"

                let! aggregateDayOfweekAs = pentry (penumL<DayOfWeek, 'u> "AggregateDayOfWeekAs") "AggregateDayOfWeekAs"

                let! asciiFileDisplayDecimalsWithMaximalPrecision =
                    pentry pbool "AsciiFile_DisplayDecimalsWithMaximalPrecision"

                let! skipTotalVolumeAndTotalOpenInterest = pentry pbool "SkipTotalVolumeAndTotalOpenInterest"

                let! vendorAssociation =
                    let l = "VendorAssociation"

                    attempt (pentry (pstring "\"None\"") l >>% None)
                    <|> (pentry (Portfolio.VendorAssociation.ParseL l) l |>> Some)

                let! maximumFilledHolidayGapSize = pentry pint32 "MaximumFilledHolidayGapSize"
                let! reuseCSICSIMSlot = pentry pbool "ReuseCSICSIMSlot"
                let! raiseHighPriceByOneTickOnFlatDays = pentry pbool "RaiseHighPriceByOneTickOnFlatDays"
                let! customStartDate = pentry pdateOnlyOption "CustomStartDate"
                let! customStopDate = pentry pdateOnlyOption "CustomStopDate"
                let! dateFormat = pentry pint32 "DateFormat"
                let! dateFormatSeparator = pentry pint32 "DateFormatSeparator"
                let! genericContractNames = pentry anyQuotedString "GenericContractNames"
                let! customYears = pentry pdateOnlyOption "CustomYears"
                let! asciiFileUseQuotes = pentry pbool "AsciiFile_UseQuotes"
                let! applySplitOnDateAfterReport = pentry pbool "ApplySplitOnDateAfterReport"
                let! applyDividendOnDateAfterReport = pentry pbool "ApplyDividendOnDateAfterReport"
                let! excelFileUseDateFormat = pentry pbool "ExcelFile_UseDateFormat"
                let! autoCorrect = pentry pbool "AutoCorrect"
                let! transferFloorOpenToElectronic = pentry pbool "TransferFloorOpenToElectronic"

                let! applyCommodityAdjustmentsToUnadjustedClose =
                    pentry pbool "ApplyCommodityAdjustmentsToUnadjustedClose"

                let! fractionalDelineator = pentry pint32 "FractionalDelineator"
                let! useSymbolLinks = pentry pbool "UseSymbolLinks"
                let! aggregateDateAsLastDayOfPeriod = pentry pbool "AggregateDateAsLastDayOfPeriod"
                let! currencySelection = pentry pint32 "CurrencySelection"
                let! fillInLastPrice = pentry pbool "FillInLastPrice"
                let! isActivePortfolio = pentry pbool "IsActivePortfolio"
                let! useCSIExtendedFilenames = pentry pbool "UseCSIExtendedFilenames"
                let! excelFileUseExpiryDateFormat = pentry pbool "ExcelFile_UseExpiryDateFormat"
                let! tradeStationCompatible = pentry pbool "TradeStationCompatible"
                let! deleteDroppedIndexFiles = pentry pbool "DeleteDroppedIndexFiles"
                let! useSpotPrice = pentry pbool "UseSpotPrice"
                let! csimFormatAddContinuousDataSeriesName = pentry pbool "CSIMFormatAddContinuousDataSeriesName"
                let! includeSundays = pentry pbool "IncludeSundays"
                let! reverseOrderExportData = pentry pbool "ReverseOrderExportData"
                let! appendAggregateFiles = pentry pbool "AppendAggregateFiles"
                let! csiCSIMMetastockHandleHolidayAs = pentry pint32 "CSI_CSIM_Metastock_HandleHolidayAs"
                let! multiplyVolumeLots = pentry pbool "MultiplyVolumeLots"
                let! useExchangeSymbol = pentry pbool "UseExchangeSymbol"
                let! activelyManageDaily = pentry pbool "ActivelyManageDaily"
                let! aggregateLastDateAsAvailable = pentry pbool "AggregateLastDateAsAvailable"
                let! skipCashDyDm = pentry pbool "SkipCashDyDm"
                let! useStandardAscii = pentry pbool "UseStandardASCII"
                let! useStockInfoFile = pentry pbool "UseStockInfoFile"

                let! inclusionList =
                    pentry (anyQuotedString |>> (fun s -> if s = "" then None else Some s)) "InclusionList"

                let! exclusionList =
                    pentry (anyQuotedString |>> (fun s -> if s = "" then None else Some s)) "ExclusionList"

                let! fillInPutCallRatios = pentry pbool "FillInPutCallRatios"
                let! minMetricHistoryID = pentry pint32 "MinMetricHistoryID"
                let! customTradingDays = pentry pdateOnlyOption "CustomTradingDays"
                let! asciiFilesHaveMarketSpecFile = pentry pbool "AsciiFilesHaveMarketSpecFile"
                let! aggregateDateAsLastTradingDayOfPeriod = pentry pbool "AggregateDateAsLastTradingDayOfPeriod"
                let! asciiFilesEndInTSV = pentry pbool "AsciiFilesEndInTSV"
                let! useUpperCaseExtension = pentry pbool "UseUpperCaseExtension"
                let! restrictSpecialStockColumns = pentry pbool "RestrictSpecialStockColumns"
                let! skipExcelCorrections = pentry pbool "SkipExcelCorrections"
                let! quarterlyMonthsIndex = pentry pint32 "QuarterlyMonthsIndex"
                let! semiannualMonthsIndex = pentry pint32 "SemiannualMonthsIndex"
                let! yearlyMonthIndex = pentry pint32 "YearlyMonthIndex"
                let! use3CharSymbol = pentry pbool "Use3CharSymbol"
                let! appendHolidayRecords = pentry pbool "AppendHolidayRecords"
                let! asciiFilesHaveHeaderDescriptionLine = pentry pbool "AsciiFilesHaveHeaderDescriptionLine"
                let! asciiFilesHavePostProcessChar = pentry pbool "AsciiFilesHavePostProcessChar"
                let! excelFileUseXLSXFormat = pentry pbool "ExcelFile_UseXLSX_Format"

                return
                    { Name = name
                      Directory = directory
                      UseAlterBackAdjust = useAlterBackAdjust
                      DeleteExpiringNFG = deleteExpiringNGF
                      FillInCashPrice = fillInCashPrice
                      IncludeSaturdays = includeSaturdays
                      RaiseNegBackAdjustSeries = raiseNegBackAdjustSeries
                      AggregateAs = aggregateAs
                      ApplyCommodityAdjustments = applyCommodityAdjustments
                      ApplyStockSplitAdjustments = applyStockSplitAdjustments
                      ApplyStockDividendAdjustments = applyStockDividendAdjustments
                      PropStockAdjustments = propStockAdjustments
                      PropStockVolumeAdjustments = propStockVolumeAdjustments
                      Use2CharSymbol = use2CharSymbol
                      Decimalize = decimalize
                      CloseOutOfRangeAdjustmentMethod = closeOutOfRangeAdjustmentMethod
                      ForceToTick = forceToTick
                      UseTradeableTick = useTradeableTick
                      CoverMutualFundHigh = coverMutualFundHigh
                      AsciiFilesHaveHeaderLine = asciiFilesHaveHeaderLine
                      FileOutputIncludeHolidays = fileOutputIncludeHolidays
                      FileOutputIncludeWeekends = fileOutputIncludeWeekends
                      FileOutputUsePreviousData = fileOutputUsePreviousData
                      FileOutputTreatHolidayByCloseOnly = fileOutputTreatHolidayByCloseOnly
                      FileOutputUsePreviousWeekdayData = fileOutputUsePreviousWeekdayData
                      FileOutputTreatWeekendByCloseOnly = fileOutputTreatWeekendByCloseOnly
                      UseCsinumInsteadOfSymbolForStocks = useCsinumInsteadOfSymbolForStocks
                      CsvFormColumns = csvFormColumns
                      CsvHasFinalLineFeed = csvHasFinalLineFeed
                      AsciiColumnMask = asciiColumnMask
                      AsciiFileName = asciiFileName
                      CSIMFormatUseContractVOI = csimFormatUseContractVOI
                      CSIFormat999FilesPerDirectory = csiFormat999FilesPerDirectory
                      CSICopyContractVOIToTotal = csiCopyContractVOIToTotal
                      CSICopyTotalVOIToContract = csiCopyTotalVOIToContract
                      CSIFormatExtendedRecordCount = csiFormatExtendedRecordCount
                      AsciiFilesEndInPrn = asciiFilesEndInPrn
                      AsciiFilesEndInTxt = asciiFilesEndInTxt
                      AutoUpdate = autoUpdate
                      CSIMFormatCascadeMethod = csimFormatCascadeMethod
                      CSIFormatCascadeMethod = csiFormatCascadeMethod
                      AggregateDateAsLastRecord = aggregateDateAsLastRecord
                      AggregateDayOfWeekAs = aggregateDayOfweekAs
                      AsciiFile_DisplayDecimalsWithMaximalPrecision = asciiFileDisplayDecimalsWithMaximalPrecision
                      SkipTotalVolumeAndTotalOpenInterest = skipTotalVolumeAndTotalOpenInterest
                      VendorAssociation = vendorAssociation
                      MaximumFilledHolidayGapSize = maximumFilledHolidayGapSize
                      ReuseCSICSIMSlot = reuseCSICSIMSlot
                      RaiseHighPriceByOneTickOnFlatDays = raiseHighPriceByOneTickOnFlatDays
                      CustomStartDate = customStartDate
                      CustomStopDate = customStopDate
                      DateFormat = dateFormat
                      DateFormatSeparator = dateFormatSeparator
                      GenericContractNames = genericContractNames
                      CustomYears = customYears
                      AsciiFile_UseQuotes = asciiFileUseQuotes
                      ApplySplitOnDateAfterReport = applySplitOnDateAfterReport
                      ApplyDividendOnDateAfterReport = applyDividendOnDateAfterReport
                      ExcelFile_UseDateFormat = excelFileUseDateFormat
                      AutoCorrect = autoCorrect
                      TransferFloorOpenToElectronic = transferFloorOpenToElectronic
                      ApplyCommodityAdjustmentsToUnadjustedClose = applyCommodityAdjustmentsToUnadjustedClose
                      FractionalDelineator = fractionalDelineator
                      UseSymbolLinks = useSymbolLinks
                      AggregateDateAsLastDayOfPeriod = aggregateDateAsLastDayOfPeriod
                      CurrencySelection = currencySelection
                      FillInLastPrice = fillInLastPrice
                      IsActivePortfolio = isActivePortfolio
                      UseCSIExtendedFilenames = useCSIExtendedFilenames
                      ExcelFile_UseExpiryDateFormat = excelFileUseExpiryDateFormat
                      TradeStationCompatible = tradeStationCompatible
                      DeleteDroppedIndexFiles = deleteDroppedIndexFiles
                      UseSpotPrice = useSpotPrice
                      CSIMFormatAddContinuousDataSeriesName = csimFormatAddContinuousDataSeriesName
                      IncludeSundays = includeSundays
                      ReverseOrderExportData = reverseOrderExportData
                      AppendAggregateFiles = appendAggregateFiles
                      CSI_CSIM_Metastock_HandleHolidayAs = csiCSIMMetastockHandleHolidayAs
                      MultiplyVolumeLots = multiplyVolumeLots
                      UseExchangeSymbol = useExchangeSymbol
                      ActivelyManageDaily = activelyManageDaily
                      AggregateLastDateAsAvailable = aggregateLastDateAsAvailable
                      SkipCashDyDm = skipCashDyDm
                      UseStandardASCII = useStandardAscii
                      UseStockInfoFile = useStockInfoFile
                      InclusionList = inclusionList
                      ExclusionList = exclusionList
                      FillInPutCallRatios = fillInPutCallRatios
                      MinMetricHistoryID = minMetricHistoryID
                      CustomTradingDays = customTradingDays
                      AsciiFilesHaveMarketSpecFile = asciiFilesHaveMarketSpecFile
                      AggregateDateAsLastTradingDayOfPeriod = aggregateDateAsLastTradingDayOfPeriod
                      AsciiFilesEndInTSV = asciiFilesEndInTSV
                      UseUpperCaseExtension = useUpperCaseExtension
                      RestrictSpecialStockColumns = restrictSpecialStockColumns
                      SkipExcelCorrections = skipExcelCorrections
                      QuarterlyMonthsIndex = quarterlyMonthsIndex
                      SemiannualMonthsIndex = semiannualMonthsIndex
                      YearlyMonthIndex = yearlyMonthIndex
                      Use3CharSymbol = use3CharSymbol
                      AppendHolidayRecords = appendHolidayRecords
                      AsciiFilesHaveHeaderDescriptionLine = asciiFilesHaveHeaderDescriptionLine
                      AsciiFilesHavePostProcessChar = asciiFilesHavePostProcessChar
                      ExcelFile_UseXLSX_Format = excelFileUseXLSXFormat }
            }

        member this.Write(sb: StringBuilder) =
            [ wquoted <@ this.Name @>
              wquoted <@ this.Directory @>
              wbool <@ this.UseAlterBackAdjust @>
              wbool <@ this.DeleteExpiringNFG @>
              wbool <@ this.FillInCashPrice @>
              wbool <@ this.IncludeSaturdays @>
              wbool <@ this.RaiseNegBackAdjustSeries @>
              wenumL "AggregateVolAs" this.AggregateAs.Volume
              wenumL "AggregateOiAs" this.AggregateAs.OpenInterest
              wenumL "AggregateCashAs" this.AggregateAs.Cash
              wbool <@ this.ApplyCommodityAdjustments @>
              wbool <@ this.ApplyStockSplitAdjustments @>
              wbool <@ this.ApplyStockDividendAdjustments @>
              wbool <@ this.PropStockAdjustments @>
              wbool <@ this.PropStockVolumeAdjustments @>
              wbool <@ this.Use2CharSymbol @>
              wbool <@ this.Decimalize @>
              wenum <@ this.CloseOutOfRangeAdjustmentMethod @>
              wbool <@ this.ForceToTick @>
              wbool <@ this.UseTradeableTick @>
              wbool <@ this.CoverMutualFundHigh @>
              wbool <@ this.AsciiFilesHaveHeaderLine @>
              wbool <@ this.FileOutputIncludeHolidays @>
              wbool <@ this.FileOutputUsePreviousData @>
              wbool <@ this.FileOutputTreatHolidayByCloseOnly @>
              wbool <@ this.FileOutputIncludeWeekends @>
              wbool <@ this.FileOutputUsePreviousWeekdayData @>
              wbool <@ this.FileOutputTreatWeekendByCloseOnly @>
              wbool <@ this.UseCsinumInsteadOfSymbolForStocks @>
              wbool <@ this.CsvFormColumns @>
              wbool <@ this.CsvHasFinalLineFeed @>
              wentity
                  <@ this.AsciiColumnMask @>
                  (Primitives.wlist (fun (x: Portfolio.ColumnMask) -> string x.ToPortfolio))
              wentity <@ this.AsciiFileName @> (Primitives.wlist (fun (x: Portfolio.FileName) -> string x.ToPortfolio))
              wbool <@ this.CSIMFormatUseContractVOI @>
              wbool <@ this.CSIFormat999FilesPerDirectory @>
              wbool <@ this.CSICopyContractVOIToTotal @>
              wbool <@ this.CSICopyTotalVOIToContract @>
              wint <@ this.CSIFormatExtendedRecordCount @>
              wbool <@ this.AsciiFilesEndInPrn @>
              wbool <@ this.AsciiFilesEndInTxt @>
              wbool <@ this.AutoUpdate @>
              wenum <@ this.CSIMFormatCascadeMethod @>
              wenum <@ this.CSIFormatCascadeMethod @>
              wbool <@ this.AggregateDateAsLastRecord @>
              wenum <@ this.AggregateDayOfWeekAs @>

              wbool <@ this.AsciiFile_DisplayDecimalsWithMaximalPrecision @>

              wbool <@ this.SkipTotalVolumeAndTotalOpenInterest @>
              wentity <@ this.VendorAssociation @> (fun x ->
                  x |> Option.map _.ToPortfolio |> Option.defaultValue "\"None\"")
              wint <@ this.MaximumFilledHolidayGapSize @>
              wbool <@ this.ReuseCSICSIMSlot @>
              wbool <@ this.RaiseHighPriceByOneTickOnFlatDays @>
              wdateOnlyOption <@ this.CustomStartDate @>
              wdateOnlyOption <@ this.CustomStopDate @>
              wint <@ this.DateFormat @>
              wint <@ this.DateFormatSeparator @>
              wquoted <@ this.GenericContractNames @>
              wdateOnlyOption <@ this.CustomYears @>
              wbool <@ this.AsciiFile_UseQuotes @>
              wbool <@ this.ApplySplitOnDateAfterReport @>
              wbool <@ this.ApplyDividendOnDateAfterReport @>
              wbool <@ this.ExcelFile_UseDateFormat @>
              wbool <@ this.AutoCorrect @>
              wbool <@ this.TransferFloorOpenToElectronic @>

              wbool <@ this.ApplyCommodityAdjustmentsToUnadjustedClose @>

              wint <@ this.FractionalDelineator @>
              wbool <@ this.UseSymbolLinks @>
              wbool <@ this.AggregateDateAsLastDayOfPeriod @>
              wint <@ this.CurrencySelection @>
              wbool <@ this.FillInLastPrice @>
              wbool <@ this.IsActivePortfolio @>
              wbool <@ this.UseCSIExtendedFilenames @>
              wbool <@ this.ExcelFile_UseExpiryDateFormat @>
              wbool <@ this.TradeStationCompatible @>
              wbool <@ this.DeleteDroppedIndexFiles @>
              wbool <@ this.UseSpotPrice @>
              wbool <@ this.CSIMFormatAddContinuousDataSeriesName @>
              wbool <@ this.IncludeSundays @>
              wbool <@ this.ReverseOrderExportData @>
              wbool <@ this.AppendAggregateFiles @>
              wint <@ this.CSI_CSIM_Metastock_HandleHolidayAs @>
              wbool <@ this.MultiplyVolumeLots @>
              wbool <@ this.UseExchangeSymbol @>
              wbool <@ this.ActivelyManageDaily @>
              wbool <@ this.AggregateLastDateAsAvailable @>
              wbool <@ this.SkipCashDyDm @>
              wbool <@ this.UseStandardASCII @>
              wbool <@ this.UseStockInfoFile @>

              wentity <@ this.InclusionList @> (Option.defaultValue "\"\"")
              wentity <@ this.ExclusionList @> (Option.defaultValue "\"\"")

              wbool <@ this.FillInPutCallRatios @>
              wint <@ this.MinMetricHistoryID @>
              wdateOnlyOption <@ this.CustomTradingDays @>
              wbool <@ this.AsciiFilesHaveMarketSpecFile @>
              wbool <@ this.AggregateDateAsLastTradingDayOfPeriod @>
              wbool <@ this.AsciiFilesEndInTSV @>
              wbool <@ this.UseUpperCaseExtension @>
              wbool <@ this.RestrictSpecialStockColumns @>
              wbool <@ this.SkipExcelCorrections @>
              wint <@ this.QuarterlyMonthsIndex @>
              wint <@ this.SemiannualMonthsIndex @>
              wint <@ this.YearlyMonthIndex @>
              wbool <@ this.Use3CharSymbol @>
              wbool <@ this.AppendHolidayRecords @>
              wbool <@ this.AsciiFilesHaveHeaderDescriptionLine @>
              wbool <@ this.AsciiFilesHavePostProcessChar @>
              wbool <@ this.ExcelFile_UseXLSX_Format @> ]
            |> List.fold
                (fun (sb: StringBuilder) -> sb.AppendLine)
                (sb.AppendLine("newportnewportnewportnewportnewportnewport"))

    module Document =
        type Directory = string

        type ComputationMethod =
            | Contract
            | Stock
            | IFG
            | NearestContracts
            | Perpetual
            | OIPerpetual
            | NearestFuture
            | BackAdjust
            | BackAdjusted
            | Gann
            | PutCallRatio

        type DetrendMethod =
            | DetrendBySecondContract
            | NotDetrended
            | DetrendBySecondDay

        type CustomPostProcessing =
            | Unknown_Language
            | VBScript_Language
            | PerlScript_Language
            | Perl_Language
            | JScript_Language
            | AnyLanguage_Language

        type FileFormat =
            | CSI
            | CSIM
            | Ascii
            | ``MS Format``
            | Excel

        type Aggregation =
            | Daily
            | Weekly
            | Monthly
            | Semiannually
            | Yearly

        type Document =
            {
                /// Underlying tradable symbol.
                Symbol: string
                CsiNum: int
                /// Used if Symbol is not present to identify market by MarketNumber.  One or the other must be present and
                /// valid.
                IsStock: bool
                /// The name of the Portfolio(logical Directory) in which the Document is to be written.  May not be omitted.
                PortfolioName: Directory
                PortfolioIndex: int
                /// Designates the type of Document.
                ComputationMethod: int
                /// Specifies method of detrending
                DetrendMethod: int
                /// “True” to have open -> 1/open, high -> 1/low, low -> 1/high, close -> 1/close.
                Inverted: bool
                /// Contains text of PostProcessing code.  Attribute Language should be provided.
                CustomPostProcessing: int
                CustomPostProcessingText: string
                CustomPostProcessingLanguageId: int
                CustomPostProcessingStudyId: int
                UpdateWithInternetPrices: bool
                /// Specify the earliest date requested (-1 for as available).
                StartDate: int
                ExtendStartDateAsDataIsAvailable: bool
                EndDate: int
                ExtendEndDateAsDataIsAvailable: bool
                /// Specifies format of Document.
                FileFormat: int
                /// Specify the character to be used when generated Ascii files ‘,’ by default.
                AsciiFileSeparator: string
                /// True if you want date to include century (1999 instead of 99).
                AsciiIncludesCentury: string
                /// Specifies the aggregation of the document.
                FilePeriod: int
                HasValidHistory: bool
                CurrentContract: int
                PreviousContract: int
                LastNFGContract: int
                LastRollDate: int
                AutoChart: bool
                FutureDays: int
                ODBCAlias: string
                ODBCParms: string
            }

        module StockDocument =
            type PutCall =
                | Put
                | Call

            type Strike = PutCall * uint

        type StockAdjustment =
            { ApplyStockSplitAdjustments: bool
              ApplySplitOnDateAfterReport: bool
              ApplyDividendOnDateAfterReport: bool
              ApplyStockDividendAdjustments: bool
              PropStockAdjustments: bool
              PropStockVolumeAdjustments: bool }

        type StockDocument =
            {
                Document: Document
                /// Delivery month for contract.
                Dydm: int
                /// An identifier for the strike price P12000 for example.  Start with P or C for Put or Call, or use negative numbers for puts and positive numbers for calls.
                Strike: int
                Rank: int
                StockAdjustment: StockAdjustment option
            }

        module DerivativeDocument =
            type DayOfMonthToRoll =
                | OnExpiration
                | DayOfMonth of uint

            type MonthsPriorToRoll =
                | OnExpiration
                | MonthOfRoll of uint

            type ValidMonths = ValidMonths of string

        module PutCallRatioDocument =
            type IncludesHistory =
                | HistoryHasBeenWritten
                | HistoryNotWanted
                | HistoryIsNeeded

        type PutCallRatioDocument =
            {
                Document: Document
                /// True to include the Cash contract as part of the group.
                IncludeCash: bool
                /// A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
                ValidMonths: DerivativeDocument.ValidMonths
                /// The number of futures (including possibly cash) to include.
                NumOfFuturesToInclude: uint
                /// Which day of the month to roll (31 for on-expiration.)
                DayOfMonthToRoll: DerivativeDocument.DayOfMonthToRoll
                /// How many months before the contract month to roll (0 for expiration month.)
                MonthsPriorToRoll: DerivativeDocument.MonthsPriorToRoll
                /// Indicates whether the contract prior to the current group should be written.  (Not guaranteed to be maintained.)
                IncludesHistory: PutCallRatioDocument.IncludesHistory
            }

        type PerpetualDocument =
            {
                Document: Document
                /// A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
                ValidMonths: DerivativeDocument.ValidMonths
                /// Forward time perspectiveForward time perspective
                MonthsAheadToViewMarket: uint
                /// Which day of the month to roll (31 for on-expiration.)
                DayOfMonthToRoll: DerivativeDocument.DayOfMonthToRoll
                /// How many months before the contract month to roll (0 for expiration month.)
                MonthsPriorToRoll: DerivativeDocument.MonthsPriorToRoll
                /// True to use OI weighting rather than time remaining.
                OIWeighted: bool
            }

        module BackAdjustDocument =
            type RollLogicType =
                | RollOnDaysBeforeExpiryType
                | RollOnDayRelativeToEndOfMonthType
                | RollOnDayRelativeToStartOfMonthType
                | RollOnOpenInterestAndVolumeType
                | RollOnOpenInterestOrVolumeType
                | RollOnVolumeType
                | RollOnOpenInterestType

            type RollWhenValue =
                | RollWhen_ReportedErrValue
                | RollWhen_Known
                | RollWhen_Reported
                | RollWhen_Anticipated

            type RollDeltaComputationType =
                | ZeroRollDelta
                | OpenToOpenRollDelta
                | CloseToCloseRollDelta
                | CloseToOpenRollDelta
                | CloseToOpenOldGapRollDelta
                | CloseToOpenNewGapRollDelta

        type BackAdjustDocument =
            {
                Document: Document
                /// A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
                ValidMonths: DerivativeDocument.ValidMonths
                /// Which day of the month to roll (31 for on-expiration.)
                DayOfMonthToRoll: DerivativeDocument.DayOfMonthToRoll
                /// How many months before the contract month to roll (0 for expiration month.)
                MonthsPriorToRoll: DerivativeDocument.MonthsPriorToRoll
                RollLogicType: BackAdjustDocument.RollLogicType
                RollWhenValue: BackAdjustDocument.RollWhenValue
                RollDeltaComputationType: BackAdjustDocument.RollDeltaComputationType
                /// Specify the number of days of confirmation, including the rolling day.  Must be at least 1.
                NumDaysConfirmation: uint32
                /// True or 1 to begin with the earliest data and step day-by-day to the current day.  “False” or “0” to begin with the current contract and prepend earlier data.
                GenerateForward: bool
                /// TODO: FIX THIS
                /// Specify to force rolling before expiration.  Must be at least 1 day, if used.
                RollPriorToExpiration: bool
            }

        type NearestFutureDocument =
            {
                Document: Document
                /// TODO: Fix this
                /// Specify which forward contract to select. Must be at least 1.  Using large numbers creates gaps.
                TargetForwardContract: uint32
                BackAdjustDocument: BackAdjustDocument
            }

        module GannDocument =
            type Month = Month of uint

        type GannDocument =
            { Document: Document
              DeliveryMonthToView: GannDocument.Month
              DayOfMonthToRoll: DerivativeDocument.DayOfMonthToRoll
              MonthsPriorToRoll: DerivativeDocument.MonthsPriorToRoll }


    open Document

    type PortfolioDocument =
        | Perpetual of Document.PutCallRatioDocument
        | Regular of Document.StockDocument

        static member Parse: Parser<PortfolioDocument, 'u> =
            parse {
                do! spaces >>. skipString "newnewnewnewnewnewnewnewnewnewnew"
                let! computationMethod = pentry pint32 "Computation Method"
                let! csiNum = pentry pint32 "csinum"
                let! isStock = pentry pbool "IsStock"
                let! detrendMethod = pentry pint32 "detrendMethod"
                let! inverted = pentry pbool "Inverted"
                let! customPostProcessing = pentry pint32 "CustomPostProcessing"
                let! customPostProcessingText = pentry anyQuotedString "CustomPostProcessingText"
                let! customPostProcessingLanguageId = pentry pint32 "CustomPostProcessing_LanguageId"
                let! customPostProcessingStudyId = pentry pint32 "CustomPostProcessing_StudyId"
                let! updateWithInternetPrices = pentry pbool "UpdateWithInternetPrices"

                let! perpetualFields =
                    if computationMethod = -1 then
                        parse {
                            let! includeCash = pentry pbool "IncludeCash"
                            let! validMonths = pentry anyQuotedString "ValidMonths"
                            let! numOfFuturesToInclude = pentry pint32 "NumOfFuturesToInclude"
                            let! dayOfMonthToRoll = pentry pint32 "DayOfMonthToRoll"
                            let! monthsPriorToRoll = pentry pint32 "MonthsPriorToRoll"
                            let! includesHistory = pentry pint32 "IncludesHistory"

                            return
                                Some(
                                    includeCash,
                                    validMonths,
                                    numOfFuturesToInclude,
                                    dayOfMonthToRoll,
                                    monthsPriorToRoll,
                                    includesHistory
                                )
                        }
                    else
                        preturn None

                let! regularFields =
                    if computationMethod <> -1 then
                        parse {
                            let! dydm = pentry pint32 "dydm"
                            let! strike = pentry pint32 "strike"
                            let! rank = pentry pint32 "Rank"

                            let! stockAdjustment =
                                if isStock then
                                    parse {
                                        let! v1 = pentry pbool "ApplyStockSplitAdjustments"
                                        let! v2 = pentry pbool "ApplySplitOnDateAfterReport"
                                        let! v3 = pentry pbool "ApplyDividendOnDateAfterReport"
                                        let! v4 = pentry pbool "ApplyStockDividendAdjustments"
                                        let! v5 = pentry pbool "PropStockAdjustments"
                                        let! v6 = pentry pbool "PropStockVolumeAdjustments"

                                        return
                                            Some
                                                { ApplyStockSplitAdjustments = v1
                                                  ApplySplitOnDateAfterReport = v2
                                                  ApplyDividendOnDateAfterReport = v3
                                                  ApplyStockDividendAdjustments = v4
                                                  PropStockAdjustments = v5
                                                  PropStockVolumeAdjustments = v6 }
                                    }
                                else
                                    preturn None

                            return Some(dydm, strike, rank, stockAdjustment)
                        }
                    else
                        preturn None

                let! extendStartDateAsDataIsAvailable = pentry pbool "ExtendStartDateAsDataIsAvailable"
                let! loadStartDate = pentry pint32 "LoadStartDate"
                let! extendEndDateAsDataIsAvailable = pentry pbool "ExtendEndDateAsDataIsAvailable"
                let! loadEndDate = pentry pint32 "LoadEndDate"
                let! hasValidHistory = pentry pbool "HasValidHistory"
                let! currentContract = pentry pint32 "CurrentContract"
                let! previousContract = pentry pint32 "PreviousContract"
                let! lastNFGContract = pentry pint32 "LastNFGContract"
                let! lastRollDate = pentry pint32 "LastRollDate"
                let! portfolioIndex = pentry pint32 "PortfolioIndex"
                let! fileFormatDoc = pentry pint32 "fileFormat"
                let! asciiFileSeparator = pentry anyQuotedString "AsciiFileSeparator"
                let! asciiIncludesCentury = pentry anyQuotedString "AsciiIncludesCentury"
                let! filePeriodDoc = pentry pint32 "filePeriod"
                let! autoChart = pentry pbool "AutoChart"
                let! futureDays = pentry pint32 "FutureDays"
                let! odbcAlias = pentry anyQuotedString "ODBCAlias"
                let! odbcParms = pentry anyQuotedString "ODBCParms"

                let common: Document =
                    { Symbol = "" // Not used in file but present in type
                      CsiNum = csiNum
                      IsStock = isStock
                      PortfolioName = "" // Not used in file but present in type
                      PortfolioIndex = portfolioIndex
                      ComputationMethod = computationMethod
                      DetrendMethod = detrendMethod
                      Inverted = inverted
                      CustomPostProcessing = customPostProcessing
                      CustomPostProcessingText = customPostProcessingText
                      CustomPostProcessingLanguageId = customPostProcessingLanguageId
                      CustomPostProcessingStudyId = customPostProcessingStudyId
                      UpdateWithInternetPrices = updateWithInternetPrices
                      StartDate = loadStartDate
                      ExtendStartDateAsDataIsAvailable = extendStartDateAsDataIsAvailable
                      EndDate = loadEndDate
                      ExtendEndDateAsDataIsAvailable = extendEndDateAsDataIsAvailable
                      FileFormat = fileFormatDoc
                      AsciiFileSeparator = asciiFileSeparator
                      AsciiIncludesCentury = asciiIncludesCentury
                      FilePeriod = filePeriodDoc
                      HasValidHistory = hasValidHistory
                      CurrentContract = currentContract
                      PreviousContract = previousContract
                      LastNFGContract = lastNFGContract
                      LastRollDate = lastRollDate
                      AutoChart = autoChart
                      FutureDays = futureDays
                      ODBCAlias = odbcAlias
                      ODBCParms = odbcParms }

                match perpetualFields, regularFields with
                | Some(includeCash,
                       validMonths,
                       numOfFuturesToInclude,
                       dayOfMonthToRoll,
                       monthsPriorToRoll,
                       includesHistory),
                  _ ->
                    return
                        PortfolioDocument.Perpetual
                            { IncludeCash = includeCash
                              ValidMonths = DerivativeDocument.ValidMonths validMonths
                              NumOfFuturesToInclude = uint numOfFuturesToInclude
                              DayOfMonthToRoll =
                                if dayOfMonthToRoll = 31 then
                                    DerivativeDocument.DayOfMonthToRoll.OnExpiration
                                else
                                    DerivativeDocument.DayOfMonth(uint dayOfMonthToRoll)
                              MonthsPriorToRoll =
                                if monthsPriorToRoll = 0 then
                                    DerivativeDocument.MonthsPriorToRoll.OnExpiration
                                else
                                    DerivativeDocument.MonthOfRoll(uint monthsPriorToRoll)
                              IncludesHistory =
                                match includesHistory with
                                | 0 -> PutCallRatioDocument.HistoryHasBeenWritten
                                | 1 -> PutCallRatioDocument.HistoryNotWanted
                                | 2 -> PutCallRatioDocument.HistoryIsNeeded
                                | _ -> PutCallRatioDocument.HistoryNotWanted
                              Document = common }
                | _, Some(dydm, strike, rank, stockAdjustment) ->
                    return
                        PortfolioDocument.Regular
                            { Document = common
                              Dydm = dydm
                              Strike = strike
                              Rank = rank
                              StockAdjustment = stockAdjustment }
                | _ -> return failwith "Invalid document fields"
            }

        member this.Write(sb: StringBuilder) =
            let common =
                match this with
                | Perpetual p -> p.Document
                | Regular r -> r.Document

            let lines =
                [ Primitives.wentity "Computation Method" common.ComputationMethod
                  Primitives.wentity "csinum" common.CsiNum
                  wbool <@ common.IsStock @>
                  Primitives.wentity "detrendMethod" common.DetrendMethod
                  wbool <@ common.Inverted @>
                  wint <@ common.CustomPostProcessing @>
                  wquoted <@ common.CustomPostProcessingText @>
                  Primitives.wentity "CustomPostProcessing_LanguageId" common.CustomPostProcessingLanguageId
                  Primitives.wentity "CustomPostProcessing_StudyId" common.CustomPostProcessingStudyId
                  wbool <@ common.UpdateWithInternetPrices @> ]

            let detailsLines =
                match this with
                | Perpetual p ->
                    [ wbool <@ p.IncludeCash @>
                      let (DerivativeDocument.ValidMonths vm) = p.ValidMonths in
                      Primitives.wentity "ValidMonths" (Primitives.wquoted vm)
                      Primitives.wentity "NumOfFuturesToInclude" (string p.NumOfFuturesToInclude)

                      Primitives.wentity
                          "DayOfMonthToRoll"
                          (match p.DayOfMonthToRoll with
                           | DerivativeDocument.DayOfMonthToRoll.OnExpiration -> "31"
                           | DerivativeDocument.DayOfMonth d -> string d)

                      Primitives.wentity
                          "MonthsPriorToRoll"
                          (match p.MonthsPriorToRoll with
                           | DerivativeDocument.MonthsPriorToRoll.OnExpiration -> "0"
                           | DerivativeDocument.MonthOfRoll m -> string m)

                      Primitives.wentity
                          "IncludesHistory"
                          (match p.IncludesHistory with
                           | PutCallRatioDocument.HistoryHasBeenWritten -> "0"
                           | PutCallRatioDocument.HistoryNotWanted -> "1"
                           | PutCallRatioDocument.HistoryIsNeeded -> "2") ]
                | Regular r ->
                    let baseRegular =
                        [ Primitives.wentity "dydm" (string r.Dydm)
                          Primitives.wentity "strike" (string r.Strike)
                          Primitives.wentity "Rank" (string r.Rank) ]

                    match r.StockAdjustment with
                    | Some sa ->
                        baseRegular
                        @ [ wbool <@ sa.ApplyStockSplitAdjustments @>
                            wbool <@ sa.ApplySplitOnDateAfterReport @>
                            wbool <@ sa.ApplyDividendOnDateAfterReport @>
                            wbool <@ sa.ApplyStockDividendAdjustments @>
                            wbool <@ sa.PropStockAdjustments @>
                            wbool <@ sa.PropStockVolumeAdjustments @> ]
                    | None -> baseRegular

            let endLines =
                [ wbool <@ common.ExtendStartDateAsDataIsAvailable @>
                  Primitives.wentity "LoadStartDate" (string common.StartDate)
                  wbool <@ common.ExtendEndDateAsDataIsAvailable @>
                  Primitives.wentity "LoadEndDate" (string common.EndDate)
                  wbool <@ common.HasValidHistory @>
                  wint <@ common.CurrentContract @>
                  wint <@ common.PreviousContract @>
                  wint <@ common.LastNFGContract @>
                  wint <@ common.LastRollDate @>
                  wint <@ common.PortfolioIndex @>
                  Primitives.wentity "fileFormat" common.FileFormat
                  wquoted <@ common.AsciiFileSeparator @>
                  wquoted <@ common.AsciiIncludesCentury @>
                  Primitives.wentity "filePeriod" common.FilePeriod
                  wbool <@ common.AutoChart @>
                  wint <@ common.FutureDays @>
                  wquoted <@ common.ODBCAlias @>
                  wquoted <@ common.ODBCParms @> ]

            lines @ detailsLines @ endLines
            |> List.fold (fun (sb: StringBuilder) -> sb.AppendLine) (sb.AppendLine("newnewnewnewnewnewnewnewnewnewnew"))

    type Header =
        { FileVersion: int32
          PortfolioCount: int32 }

        static member Parse: Parser<Header, 'u> =
            pipe2
                ((pentry pint32 "File Version")
                 >>= (fun x -> if x = 211 then preturn x else fail "fileVersion"))
                (pentry pint32 "Portfolio Count")
                (fun fileVersion portfolioCount ->
                    { FileVersion = fileVersion
                      PortfolioCount = portfolioCount })

        member this.Write(sb: StringBuilder) =
            [ Primitives.wentity "File Version" this.FileVersion
              Primitives.wentity "Portfolio Count" this.PortfolioCount ]
            |> List.fold (fun (sb: StringBuilder) -> sb.AppendLine) sb


    type PortfolioFile =
        { Header: Header
          Portfolios: Portfolio list
          FileCount: int32
          Documents: PortfolioDocument list }

        static member Parse: Parser<PortfolioFile, 'u> =
            parse {
                let! header = Header.Parse
                let! portfolios = parray header.PortfolioCount Portfolio.Parse |>> Array.toList
                do! spaces >>. skipString "donewithportfolios"
                let! fileCount = pentry pint32 "File Count"
                let! documents = parray fileCount PortfolioDocument.Parse |>> Array.toList

                return
                    { Header = header
                      Portfolios = portfolios
                      FileCount = fileCount
                      Documents = documents }
            }

    let parsePortfolioFile (path: string) u =
        let string = File.ReadAllText(path, Encoding.Latin1)
        runParserOnString PortfolioFile.Parse u path string

    let writePortfolioFile (path: string) (portfolioFile: PortfolioFile) =
        StringBuilder()
        |> portfolioFile.Header.Write
        |> (fun sb -> portfolioFile.Portfolios |> List.fold (fun sb p -> p.Write sb) sb)
        |> (fun sb -> sb.AppendLine "donewithportfolios")
        |> (fun sb -> sb.AppendLine(Primitives.wentity "File Count" (portfolioFile.FileCount |> string)))
        |> (fun sb -> portfolioFile.Documents |> List.fold (fun sb d -> d.Write sb) sb)
        |> (fun sb -> File.WriteAllText(path, sb.ToString(), Encoding.Latin1))

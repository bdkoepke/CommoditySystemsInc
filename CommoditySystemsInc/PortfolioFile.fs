namespace CommoditySystemsInc

open System
open System.IO
open System.Text
open FParsec
open Microsoft.FSharp.Quotations
open Microsoft.FSharp.Quotations.Patterns

module PortfolioFile =

    type Header =
        { FileVersion: int32
          PortfolioCount: int32 }

    let pentry<'a, 'u> (parser: Parser<'a, 'u>) (name: string) =
        spaces >>. parser .>> skipChar ' ' .>> skipString name <?> name

    let pHeader =
        pipe2
            ((pentry pint32 "File Version")
             >>= (fun x -> if x = 211 then preturn x else fail "fileVersion"))
            (pentry pint32 "Portfolio Count")
            (fun fileVersion portfolioCount ->
                { FileVersion = fileVersion
                  PortfolioCount = portfolioCount })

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
            /// Used if Symbol is not present to identify market by MarketNumber.  One or the other must be present and
            /// valid.
            IsStock: bool
            /// The name of the Portfolio(logical Directory) in which the Document is to be written.  May not be omitted.
            PortfolioName: Directory
            /// Designates the type of Document.
            ComputationMethod: ComputationMethod
            /// Specifies method of detrending
            DetrendMethod: DetrendMethod
            /// “True” to have open -> 1/open, high -> 1/low, low -> 1/high, close -> 1/close.
            Inverted: bool
            /// Contains text of PostProcessing code.  Attribute Language should be provided.
            CustomPostProcessing: CustomPostProcessing
            /// Specify the earliest date requested (-1 for as available).
            StartDate: DateOnly
            EndDate: DateOnly
            /// Specifies format of Document.
            FileFormat: option<FileFormat>
            /// Specify the character to be used when generated Ascii files ‘,’ by default.
            AsciiFileSeparator: option<char>
            /// True if you want date to include century (1999 instead of 99).
            AsciiIncludesCentury: bool
            /// Specifies the aggregation of the document.
            FilePeriod: Aggregation
        }

    type PutCall =
        | Put
        | Call

    type Strike = PutCall of uint

    type IncludesHistory =
        | HistoryHasBeenWritten
        | HistoryNotWanted
        | HistoryIsNeeded

    type StockDocument =
        {
            Document: Document
            /// Delivery month for contract.
            Dydm: DateOnly
            /// An identifier for the strike price P12000 for example.  Start with P or C for Put or Call, or use negative numbers for puts and positive numbers for calls.
            Strike: Strike
        }

    type DayOfMonthToRoll =
        | OnExpiration
        | DayOfMonth of uint

    type MonthsPriorToRoll =
        | OnExpiration
        | MonthOfRoll of uint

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

    type ValidMonths = ValidMonths of string

    type PutCallRatioDocument =
        {
            /// True to include the Cash contract as part of the group.
            IncludeCash: bool
            /// A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
            ValidMonths: ValidMonths
            /// The number of futures (including possibly cash) to include.
            NumOfFuturesToInclude: uint
            /// Which day of the month to roll (31 for on-expiration.)
            DayOfMonthToRoll: DayOfMonthToRoll
            /// How many months before the contract month to roll (0 for expiration month.)
            MonthsPriorToRoll: MonthsPriorToRoll
            /// Indicates whether the contract prior to the current group should be written.  (Not guaranteed to be maintained.)
            IncludesHistory: IncludesHistory
            Document: Document
        }

    type PerpetualDocument =
        {
            /// A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
            ValidMonths: ValidMonths
            /// Forward time perspectiveForward time perspective
            MonthsAheadToViewMarket: uint
            /// Which day of the month to roll (31 for on-expiration.)
            DayOfMonthToRoll: DayOfMonthToRoll
            /// How many months before the contract month to roll (0 for expiration month.)
            MonthsPriorToRoll: MonthsPriorToRoll
            /// True to use OI weighting rather than time remaining.
            OIWeighted: bool
            Document: Document
        }

    type BackAdjustDocument =
        {
            /// A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
            ValidMonths: ValidMonths
            /// Which day of the month to roll (31 for on-expiration.)
            DayOfMonthToRoll: DayOfMonthToRoll
            /// How many months before the contract month to roll (0 for expiration month.)
            MonthsPriorToRoll: MonthsPriorToRoll
            RollLogicType: RollLogicType
            RollWhenValue: RollWhenValue
            RollDeltaComputationType: RollDeltaComputationType
            /// Specify the number of days of confirmation including the rolling day.  Must be at least 1.
            NumDaysConfirmation: uint32
            /// True or 1 to begin with the earliest data and step day-by-day to the current day.  “False” or “0” to begin with the current contract and prepend earlier data.
            GenerateForward: bool
            /// TODO: FIX THIS
            /// Specify to force rolling before expiration.  Must be at least 1 day, if used.
            RollPriorToExpiration: bool
            Document: Document
        }

    type NearestFuture =
        {
            /// TODO: Fix this
            /// Specify which forward contract to select. Must be at least 1.  Using large numbers creates gaps.
            TargetForwardContract: uint32
            BackAdjustDocument: BackAdjustDocument
        }

    type Month = Month of uint

    type GannDocument =
        { DeliveryMonthToView: Month
          DayOfMonthToRoll: DayOfMonthToRoll
          MonthsPriorToRoll: MonthsPriorToRoll }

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

    type AggregateDayOfWeek =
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

    type AggregateAs =
        { Volume: Aggregate
          OpenInterest: Aggregate
          Cash: AggregateCash }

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
            AggregateAs: AggregateAs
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
            CloseOutOfRangeAdjustmentMethod: AdjustmentMethod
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
            AsciiColumnMask: ColumnMask list
            /// Specifies what information is used to generate file names for Ascii and Excel output.
            /// See Portfolio -> Edit Portfolio for options.
            AsciiFileName: FileName list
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
            CSIMFormatCascadeMethod: CascadeMethod
            CSIFormatCascadeMethod: CascadeMethod
            /// "True" if weekly, monthly, quarterly, and annual Documents should end on the date of the last data available.
            /// For a weekly file generated after the close on Tuesday, the records would be Friday, Friday, …, Friday,
            /// Tuesday.
            /// If not "True", all records are on the same day of the week.
            /// Necessary for some software.
            /// TODO: Merge these two fields
            AggregateDateAsLastRecord: bool
            /// If "AggregateDateAsLastRecord" is not "True", then what day of the week should the aggregate data be assigned
            /// to.
            AggregateDayOfWeekAs: AggregateDayOfWeek
            /// "True" is decimal output Ascii/Excel files should be written with 8 decimal digits rather than the minimal
            /// number of digits to express the quantity.
            AsciiFile_DisplayDecimalsWithMaximalPrecision: bool
            /// "True" if the Total Volume and Open Interest are not needed.
            /// Speeds processing.
            SkipTotalVolumeAndTotalOpenInterest: bool
            /// Specifies what Charting Software the portfolio is associated with.
            VendorAssociation: option<VendorAssociation>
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

    let pAggregate<'u> : Parser<AggregateAs, 'u> =
        pipe3
            (penumEntry<Aggregate, 'u> "AggregateVolAs")
            (penumEntry<Aggregate, 'u> "AggregateOiAs")
            (penumEntry<AggregateCash, 'u> "AggregateCashAs")
            (fun vol oi cash ->
                { Volume = vol
                  OpenInterest = oi
                  Cash = cash })

    let pColumnMaskList<'u> =
        between (pchar '"') (pchar '"') (many (notFollowedBy (pchar '"') >>. ColumnMask.ParseL "ColumnMask"))

    let pFileNameList<'u> =
        between (pchar '"') (pchar '"') (many (notFollowedBy (pchar '"') >>. FileName.ParseL "FileName"))

    let pDateOnlyOption<'u> =
        pint32
        |>> (fun x ->
            if x = -1 then
                None
            else
                let year = x / 10000
                let month = (x % 10000) / 100
                let day = x % 100
                Some(DateOnly(year, month, day)))

    let pVendorAssociationOption<'u> =
        anyQuotedString
        >>= (fun s ->
            if s = "None" then
                preturn None
            else
                match s with
                | "vantpnt5" -> preturn (Some VantagePoint5)
                | "vantpnt6" -> preturn (Some VantagePoint6)
                | "vantpntx" -> preturn (Some VantagePointX)
                | "smm" -> preturn (Some StockMarketMagic)
                | "odatcts" -> preturn (Some OneDayAtATimeContinuous)
                | "odatfut" -> preturn (Some OneDayAtATimeFutures)
                | "odatstk" -> preturn (Some OneDayAtATimeStock)
                | "natorder" -> preturn (Some NaturalOrder)
                | "omnifut" -> preturn (Some OmniTraderFutures)
                | "omnistk" -> preturn (Some OmniTraderStock)
                | _ -> fail $"Unknown VendorAssociation {s}")

    let pPortfolio: Parser<Portfolio, unit> =
        parse {
            do! spaces >>. skipString "newportnewportnewportnewportnewportnewport"
            let! name = pentry anyQuotedString "Name"
            let! directory = pentry anyQuotedString "Directory"
            let! useAlterBackAdjust = pentry pbool "UseAlterBackAdjust"
            let! deleteExpiringNGF = pentry pbool "DeleteExpiringNFG"
            let! fillInCashPrice = pentry pbool "FillInCashPrice"
            let! includeSaturdays = pentry pbool "IncludeSaturdays"
            let! raiseNegBackAdjustSeries = pentry pbool "RaiseNegBackAdjustSeries"
            let! aggregateAs = pAggregate
            let! applyCommodityAdjustments = pentry pbool "ApplyCommodityAdjustments"
            let! applyStockSplitAdjustments = pentry pbool "ApplyStockSplitAdjustments"
            let! applyStockDividendAdjustments = pentry pbool "ApplyStockDividendAdjustments"
            let! propStockAdjustments = pentry pbool "PropStockAdjustments"
            let! propStockVolumeAdjustments = pentry pbool "PropStockVolumeAdjustments"
            let! use2CharSymbol = pentry pbool "Use2CharSymbol"
            let! decimalize = pentry pbool "Decimalize"

            let! closeOutOfRangeAdjustmentMethod =
                pentry
                    (penumL<AdjustmentMethod, unit> "CloseOutOfRangeAdjustmentMethod")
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
            let! asciiColumnMask = pentry pColumnMaskList "AsciiColumnMask"
            let! asciiFileName = pentry pFileNameList "AsciiFileName"
            let! csimFormatUseContractVOI = pentry pbool "CSIMFormatUseContractVOI"
            let! csiFormat999FilesPerDirectory = pentry pbool "CSIFormat999FilesPerDirectory"
            let! csiCopyContractVOIToTotal = pentry pbool "CSICopyContractVOIToTotal"
            let! csiCopyTotalVOIToContract = pentry pbool "CSICopyTotalVOIToContract"
            let! csiFormatExtendedRecordCount = pentry pint32 "CSIFormatExtendedRecordCount"
            let! asciiFilesEndInPrn = pentry pbool "AsciiFilesEndInPrn"
            let! asciiFilesEndInTxt = pentry pbool "AsciiFilesEndInTxt"
            let! autoUpdate = pentry pbool "AutoUpdate"

            let! csimFormatCascadeMethod =
                pentry (penumL<CascadeMethod, unit> "CSIMFormatCascadeMethod") "CSIMFormatCascadeMethod"

            let! csiFormatCascadeMethod =
                pentry (penumL<CascadeMethod, unit> "CSIFormatCascadeMethod") "CSIFormatCascadeMethod"

            let! aggregateDateAsLastRecord = pentry pbool "AggregateDateAsLastRecord"

            let! aggregateDayOfweekAs =
                pentry (penumL<AggregateDayOfWeek, unit> "AggregateDayOfWeekAs") "AggregateDayOfWeekAs"

            let! asciiFileDisplayDecimalsWithMaximalPrecision =
                pentry pbool "AsciiFile_DisplayDecimalsWithMaximalPrecision"

            let! skipTotalVolumeAndTotalOpenInterest = pentry pbool "SkipTotalVolumeAndTotalOpenInterest"
            let! vendorAssociation = pentry pVendorAssociationOption "VendorAssociation"
            let! maximumFilledHolidayGapSize = pentry pint32 "MaximumFilledHolidayGapSize"
            let! reuseCSICSIMSlot = pentry pbool "ReuseCSICSIMSlot"
            let! raiseHighPriceByOneTickOnFlatDays = pentry pbool "RaiseHighPriceByOneTickOnFlatDays"
            let! customStartDate = pentry pDateOnlyOption "CustomStartDate"
            let! customStopDate = pentry pDateOnlyOption "CustomStopDate"
            let! dateFormat = pentry pint32 "DateFormat"
            let! dateFormatSeparator = pentry pint32 "DateFormatSeparator"
            let! genericContractNames = pentry anyQuotedString "GenericContractNames"
            let! customYears = pentry pDateOnlyOption "CustomYears"
            let! asciiFileUseQuotes = pentry pbool "AsciiFile_UseQuotes"
            let! applySplitOnDateAfterReport = pentry pbool "ApplySplitOnDateAfterReport"
            let! applyDividendOnDateAfterReport = pentry pbool "ApplyDividendOnDateAfterReport"
            let! excelFileUseDateFormat = pentry pbool "ExcelFile_UseDateFormat"
            let! autoCorrect = pentry pbool "AutoCorrect"
            let! transferFloorOpenToElectronic = pentry pbool "TransferFloorOpenToElectronic"
            let! applyCommodityAdjustmentsToUnadjustedClose = pentry pbool "ApplyCommodityAdjustmentsToUnadjustedClose"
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
            let! inclusionList = pentry (anyQuotedString |>> (fun s -> if s = "" then None else Some s)) "InclusionList"
            let! exclusionList = pentry (anyQuotedString |>> (fun s -> if s = "" then None else Some s)) "ExclusionList"
            let! fillInPutCallRatios = pentry pbool "FillInPutCallRatios"
            let! minMetricHistoryID = pentry pint32 "MinMetricHistoryID"
            let! customTradingDays = pentry pDateOnlyOption "CustomTradingDays"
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

    type PortfolioDocument =
        {
            ComputationMethod: int
            CsiNum: int
            IsStock: bool
            DetrendMethod: int
            Inverted: bool
            CustomPostProcessing: int
            CustomPostProcessingText: string
            CustomPostProcessingLanguageId: int
            CustomPostProcessingStudyId: int
            UpdateWithInternetPrices: bool

            /// Perpetual fields (if ComputationMethod = -1)
            IncludeCash: bool option
            ValidMonths: string option
            NumOfFuturesToInclude: int option
            DayOfMonthToRoll: int option
            MonthsPriorToRoll: int option
            IncludesHistory: int option

            /// Commodity/Stock fields (if ComputationMethod <> -1)
            Dydm: int option
            Strike: int option
            Rank: int option

            /// Stock fields (if IsStock = 1)
            ApplyStockSplitAdjustments: bool option
            ApplySplitOnDateAfterReport: bool option
            ApplyDividendOnDateAfterReport: bool option
            ApplyStockDividendAdjustments: bool option
            PropStockAdjustments: bool option
            PropStockVolumeAdjustments: bool option

            ExtendStartDateAsDataIsAvailable: bool
            LoadStartDate: int
            ExtendEndDateAsDataIsAvailable: bool
            LoadEndDate: int
            HasValidHistory: bool
            CurrentContract: int
            PreviousContract: int
            LastNFGContract: int
            LastRollDate: int
            PortfolioIndex: int
            FileFormat: int
            AsciiFileSeparator: string
            AsciiIncludesCentury: string
            FilePeriod: int
            AutoChart: bool
            FutureDays: int
            ODBCAlias: string
            ODBCParms: string
        }

    type PortfolioFile =
        { Header: Header
          Portfolios: Portfolio list
          FileCount: int32
          Documents: PortfolioDocument list }

    let pPortfolioDocument: Parser<PortfolioDocument, unit> =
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

            let! includeCash,
                 validMonths,
                 numOfFuturesToInclude,
                 dayOfMonthToRollDoc,
                 monthsPriorToRollDoc,
                 includesHistoryDoc =
                if computationMethod = -1 then
                    parse {
                        let! v1 = pentry pbool "IncludeCash"
                        let! v2 = pentry anyQuotedString "ValidMonths"
                        let! v3 = pentry pint32 "NumOfFuturesToInclude"
                        let! v4 = pentry pint32 "DayOfMonthToRoll"
                        let! v5 = pentry pint32 "MonthsPriorToRoll"
                        let! v6 = pentry pint32 "IncludesHistory"
                        return (Some v1, Some v2, Some v3, Some v4, Some v5, Some v6)
                    }
                else
                    preturn (None, None, None, None, None, None)

            let! dydm, strike, rank =
                if computationMethod <> -1 then
                    parse {
                        let! v1 = pentry pint32 "dydm"
                        let! v2 = pentry pint32 "strike"
                        let! v3 = pentry pint32 "Rank"
                        return (Some v1, Some v2, Some v3)
                    }
                else
                    preturn (None, None, None)

            let! applyStockSplitAdjustments,
                 applySplitOnDateAfterReport,
                 applyDividendOnDateAfterReport,
                 applyStockDividendAdjustments,
                 propStockAdjustments,
                 propStockVolumeAdjustments =
                if isStock then
                    parse {
                        let! v1 = pentry pbool "ApplyStockSplitAdjustments"
                        let! v2 = pentry pbool "ApplySplitOnDateAfterReport"
                        let! v3 = pentry pbool "ApplyDividendOnDateAfterReport"
                        let! v4 = pentry pbool "ApplyStockDividendAdjustments"
                        let! v5 = pentry pbool "PropStockAdjustments"
                        let! v6 = pentry pbool "PropStockVolumeAdjustments"
                        return (Some v1, Some v2, Some v3, Some v4, Some v5, Some v6)
                    }
                else
                    preturn (None, None, None, None, None, None)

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

            return
                { ComputationMethod = computationMethod
                  CsiNum = csiNum
                  IsStock = isStock
                  DetrendMethod = detrendMethod
                  Inverted = inverted
                  CustomPostProcessing = customPostProcessing
                  CustomPostProcessingText = customPostProcessingText
                  CustomPostProcessingLanguageId = customPostProcessingLanguageId
                  CustomPostProcessingStudyId = customPostProcessingStudyId
                  UpdateWithInternetPrices = updateWithInternetPrices
                  IncludeCash = includeCash
                  ValidMonths = validMonths
                  NumOfFuturesToInclude = numOfFuturesToInclude
                  DayOfMonthToRoll = dayOfMonthToRollDoc
                  MonthsPriorToRoll = monthsPriorToRollDoc
                  IncludesHistory = includesHistoryDoc
                  Dydm = dydm
                  Strike = strike
                  Rank = rank
                  ApplyStockSplitAdjustments = applyStockSplitAdjustments
                  ApplySplitOnDateAfterReport = applySplitOnDateAfterReport
                  ApplyDividendOnDateAfterReport = applyDividendOnDateAfterReport
                  ApplyStockDividendAdjustments = applyStockDividendAdjustments
                  PropStockAdjustments = propStockAdjustments
                  PropStockVolumeAdjustments = propStockVolumeAdjustments
                  ExtendStartDateAsDataIsAvailable = extendStartDateAsDataIsAvailable
                  LoadStartDate = loadStartDate
                  ExtendEndDateAsDataIsAvailable = extendEndDateAsDataIsAvailable
                  LoadEndDate = loadEndDate
                  HasValidHistory = hasValidHistory
                  CurrentContract = currentContract
                  PreviousContract = previousContract
                  LastNFGContract = lastNFGContract
                  LastRollDate = lastRollDate
                  PortfolioIndex = portfolioIndex
                  FileFormat = fileFormatDoc
                  AsciiFileSeparator = asciiFileSeparator
                  AsciiIncludesCentury = asciiIncludesCentury
                  FilePeriod = filePeriodDoc
                  AutoChart = autoChart
                  FutureDays = futureDays
                  ODBCAlias = odbcAlias
                  ODBCParms = odbcParms }
        }

    let pPortfolioFile =
        parse {
            let! header = pHeader
            let! portfolios = parray header.PortfolioCount pPortfolio |>> Array.toList
            do! spaces >>. skipString "donewithportfolios"
            let! fileCount = pentry pint32 "File Count"
            let! documents = parray fileCount pPortfolioDocument |>> Array.toList

            return
                { Header = header
                  Portfolios = portfolios
                  FileCount = fileCount
                  Documents = documents }
        }

    let parsePortfolioFile (path: string) =
        let string = File.ReadAllText(path, Encoding.Latin1)
        runParserOnString pPortfolioFile () path string

    let writePortfolioFile (path: string) (portfolioFile: PortfolioFile) =
        let inline boolEntity b = if b then "1" else "0"
        let inline quotedEntity s = "\"" + s + "\""
        let inline enumEntity (e: 'T when 'T: enum<int>) = (int e).ToString()
        let inline nameValueEntity name value = $"{value} {name}"

        let inline dateOptionEntity (d: DateOnly option) =
            match d with
            | Some d -> d.ToString("yyyyMMdd")
            | None -> "-1"

        let inline vendorAssociationEntity (v: VendorAssociation option) =
            match v with
            | None -> quotedEntity "None"
            | Some VantagePoint5 -> quotedEntity "vantpnt5"
            | Some VantagePoint6 -> quotedEntity "vantpnt6"
            | Some VantagePointX -> quotedEntity "vantpntx"
            | Some StockMarketMagic -> quotedEntity "smm"
            | Some OneDayAtATimeContinuous -> quotedEntity "odatcts"
            | Some OneDayAtATimeFutures -> quotedEntity "odatfut"
            | Some OneDayAtATimeStock -> quotedEntity "odatstk"
            | Some NaturalOrder -> quotedEntity "natorder"
            | Some OmniTraderFutures -> quotedEntity "omnifut"
            | Some OmniTraderStock -> quotedEntity "omnistk"

        let inline listEntity (toEntityPart: 'a -> string) (items: 'a list) =
            items |> List.map toEntityPart |> String.concat "" |> quotedEntity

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

        let inline wNameValue (q: Expr<'a>) (f: 'a -> string) =
            let name = getName q
            let value = getValue q :?> 'a
            nameValueEntity name (f value)

        let inline wOption (q: Expr<'T option>) (f: 'T -> string) =
            let name = getName q

            match getValue q :?> 'T option with
            | Some item -> nameValueEntity name (f item) |> Some
            | None -> None

        let inline wBool (q: Expr<bool>) = wNameValue q boolEntity
        let inline wQuoted (q: Expr<string>) = wNameValue q quotedEntity
        let inline wEnum (q: Expr<'T>) = wNameValue q enumEntity
        let inline wInt (q: Expr<int>) = wNameValue q string
        let inline wOptionDate (q: Expr<DateOnly option>) = wNameValue q dateOptionEntity

        let inline wColumnMaskList q =
            wNameValue q (listEntity (fun (x: ColumnMask) -> string x.ToPortfolio))

        let inline wFileNameList q =
            wNameValue q (listEntity (fun (x: FileName) -> string x.ToPortfolio))

        let inline wEnumName name value = nameValueEntity name (enumEntity value)

        let inline wOptionEntityName name opt f =
            opt |> Option.map (nameValueEntity name << f)

        let sb = StringBuilder()

        [ nameValueEntity "File Version" portfolioFile.Header.FileVersion
          nameValueEntity "Portfolio Count" portfolioFile.Header.PortfolioCount ]
        |> List.iter (sb.AppendLine >> ignore)

        for p in portfolioFile.Portfolios do
            sb.AppendLine("newportnewportnewportnewportnewportnewport") |> ignore

            [ wQuoted <@ p.Name @>
              wQuoted <@ p.Directory @>
              wBool <@ p.UseAlterBackAdjust @>
              wBool <@ p.DeleteExpiringNFG @>
              wBool <@ p.FillInCashPrice @>
              wBool <@ p.IncludeSaturdays @>
              wBool <@ p.RaiseNegBackAdjustSeries @>
              wEnumName "AggregateVolAs" p.AggregateAs.Volume
              wEnumName "AggregateOiAs" p.AggregateAs.OpenInterest
              wEnumName "AggregateCashAs" p.AggregateAs.Cash
              wBool <@ p.ApplyCommodityAdjustments @>
              wBool <@ p.ApplyStockSplitAdjustments @>
              wBool <@ p.ApplyStockDividendAdjustments @>
              wBool <@ p.PropStockAdjustments @>
              wBool <@ p.PropStockVolumeAdjustments @>
              wBool <@ p.Use2CharSymbol @>
              wBool <@ p.Decimalize @>
              wEnum <@ p.CloseOutOfRangeAdjustmentMethod @>
              wBool <@ p.ForceToTick @>
              wBool <@ p.UseTradeableTick @>
              wBool <@ p.CoverMutualFundHigh @>
              wBool <@ p.AsciiFilesHaveHeaderLine @>
              wBool <@ p.FileOutputIncludeHolidays @>
              wBool <@ p.FileOutputUsePreviousData @>
              wBool <@ p.FileOutputTreatHolidayByCloseOnly @>
              wBool <@ p.FileOutputIncludeWeekends @>
              wBool <@ p.FileOutputUsePreviousWeekdayData @>
              wBool <@ p.FileOutputTreatWeekendByCloseOnly @>
              wBool <@ p.UseCsinumInsteadOfSymbolForStocks @>
              wBool <@ p.CsvFormColumns @>
              wBool <@ p.CsvHasFinalLineFeed @>
              wColumnMaskList <@ p.AsciiColumnMask @>
              wFileNameList <@ p.AsciiFileName @>
              wBool <@ p.CSIMFormatUseContractVOI @>
              wBool <@ p.CSIFormat999FilesPerDirectory @>
              wBool <@ p.CSICopyContractVOIToTotal @>
              wBool <@ p.CSICopyTotalVOIToContract @>
              wInt <@ p.CSIFormatExtendedRecordCount @>
              wBool <@ p.AsciiFilesEndInPrn @>
              wBool <@ p.AsciiFilesEndInTxt @>
              wBool <@ p.AutoUpdate @>
              wEnum <@ p.CSIMFormatCascadeMethod @>
              wEnum <@ p.CSIFormatCascadeMethod @>
              wBool <@ p.AggregateDateAsLastRecord @>
              wEnum <@ p.AggregateDayOfWeekAs @>

              wBool <@ p.AsciiFile_DisplayDecimalsWithMaximalPrecision @>

              wBool <@ p.SkipTotalVolumeAndTotalOpenInterest @>
              wNameValue <@ p.VendorAssociation @> vendorAssociationEntity
              wInt <@ p.MaximumFilledHolidayGapSize @>
              wBool <@ p.ReuseCSICSIMSlot @>
              wBool <@ p.RaiseHighPriceByOneTickOnFlatDays @>
              wOptionDate <@ p.CustomStartDate @>
              wOptionDate <@ p.CustomStopDate @>
              wInt <@ p.DateFormat @>
              wInt <@ p.DateFormatSeparator @>
              wQuoted <@ p.GenericContractNames @>
              wOptionDate <@ p.CustomYears @>
              wBool <@ p.AsciiFile_UseQuotes @>
              wBool <@ p.ApplySplitOnDateAfterReport @>
              wBool <@ p.ApplyDividendOnDateAfterReport @>
              wBool <@ p.ExcelFile_UseDateFormat @>
              wBool <@ p.AutoCorrect @>
              wBool <@ p.TransferFloorOpenToElectronic @>

              wBool <@ p.ApplyCommodityAdjustmentsToUnadjustedClose @>

              wInt <@ p.FractionalDelineator @>
              wBool <@ p.UseSymbolLinks @>
              wBool <@ p.AggregateDateAsLastDayOfPeriod @>
              wInt <@ p.CurrencySelection @>
              wBool <@ p.FillInLastPrice @>
              wBool <@ p.IsActivePortfolio @>
              wBool <@ p.UseCSIExtendedFilenames @>
              wBool <@ p.ExcelFile_UseExpiryDateFormat @>
              wBool <@ p.TradeStationCompatible @>
              wBool <@ p.DeleteDroppedIndexFiles @>
              wBool <@ p.UseSpotPrice @>
              wBool <@ p.CSIMFormatAddContinuousDataSeriesName @>
              wBool <@ p.IncludeSundays @>
              wBool <@ p.ReverseOrderExportData @>
              wBool <@ p.AppendAggregateFiles @>
              wInt <@ p.CSI_CSIM_Metastock_HandleHolidayAs @>
              wBool <@ p.MultiplyVolumeLots @>
              wBool <@ p.UseExchangeSymbol @>
              wBool <@ p.ActivelyManageDaily @>
              wBool <@ p.AggregateLastDateAsAvailable @>
              wBool <@ p.SkipCashDyDm @>
              wBool <@ p.UseStandardASCII @>
              wBool <@ p.UseStockInfoFile @>

              wNameValue <@ p.InclusionList @> (Option.defaultValue "\"\"")
              wNameValue <@ p.ExclusionList @> (Option.defaultValue "\"\"")

              wBool <@ p.FillInPutCallRatios @>
              wInt <@ p.MinMetricHistoryID @>
              wOptionDate <@ p.CustomTradingDays @>
              wBool <@ p.AsciiFilesHaveMarketSpecFile @>
              wBool <@ p.AggregateDateAsLastTradingDayOfPeriod @>
              wBool <@ p.AsciiFilesEndInTSV @>
              wBool <@ p.UseUpperCaseExtension @>
              wBool <@ p.RestrictSpecialStockColumns @>
              wBool <@ p.SkipExcelCorrections @>
              wInt <@ p.QuarterlyMonthsIndex @>
              wInt <@ p.SemiannualMonthsIndex @>
              wInt <@ p.YearlyMonthIndex @>
              wBool <@ p.Use3CharSymbol @>
              wBool <@ p.AppendHolidayRecords @>
              wBool <@ p.AsciiFilesHaveHeaderDescriptionLine @>
              wBool <@ p.AsciiFilesHavePostProcessChar @>
              wBool <@ p.ExcelFile_UseXLSX_Format @> ]
            |> List.iter (sb.AppendLine >> ignore)

        sb.AppendLine("donewithportfolios").AppendLine(nameValueEntity "File Count" (portfolioFile.FileCount |> string))
        |> ignore

        for d in portfolioFile.Documents do
            sb.AppendLine("newnewnewnewnewnewnewnewnewnewnew") |> ignore

            [ nameValueEntity "Computation Method" d.ComputationMethod
              nameValueEntity "csinum" d.CsiNum
              wBool <@ d.IsStock @>
              nameValueEntity "detrendMethod" d.DetrendMethod
              wBool <@ d.Inverted @>
              wInt <@ d.CustomPostProcessing @>
              wQuoted <@ d.CustomPostProcessingText @>
              nameValueEntity "CustomPostProcessing_LanguageId" d.CustomPostProcessingLanguageId
              nameValueEntity "CustomPostProcessing_StudyId" d.CustomPostProcessingStudyId
              wBool <@ d.UpdateWithInternetPrices @> ]
            |> List.iter (sb.AppendLine >> ignore)

            [ wOption <@ d.IncludeCash @> boolEntity
              wOption <@ d.ValidMonths @> quotedEntity
              wOption <@ d.NumOfFuturesToInclude @> string
              wOption <@ d.DayOfMonthToRoll @> string
              wOption <@ d.MonthsPriorToRoll @> string
              wOption <@ d.IncludesHistory @> string
              wOptionEntityName "dydm" d.Dydm string
              wOptionEntityName "strike" d.Strike string
              wOption <@ d.Rank @> string

              wOption <@ d.ApplyStockSplitAdjustments @> boolEntity
              wOption <@ d.ApplySplitOnDateAfterReport @> boolEntity
              wOption <@ d.ApplyDividendOnDateAfterReport @> boolEntity
              wOption <@ d.ApplyStockDividendAdjustments @> boolEntity
              wOption <@ d.PropStockAdjustments @> boolEntity
              wOption <@ d.PropStockVolumeAdjustments @> boolEntity ]
            |> List.choose id
            |> List.iter (sb.AppendLine >> ignore)

            [ wBool <@ d.ExtendStartDateAsDataIsAvailable @>
              wInt <@ d.LoadStartDate @>
              wBool <@ d.ExtendEndDateAsDataIsAvailable @>
              wInt <@ d.LoadEndDate @>
              wBool <@ d.HasValidHistory @>
              wInt <@ d.CurrentContract @>
              wInt <@ d.PreviousContract @>
              wInt <@ d.LastNFGContract @>
              wInt <@ d.LastRollDate @>
              wInt <@ d.PortfolioIndex @>
              nameValueEntity "fileFormat" d.FileFormat
              wQuoted <@ d.AsciiFileSeparator @>
              wQuoted <@ d.AsciiIncludesCentury @>
              nameValueEntity "filePeriod" d.FilePeriod
              wBool <@ d.AutoChart @>
              wInt <@ d.FutureDays @>
              wQuoted <@ d.ODBCAlias @>
              wQuoted <@ d.ODBCParms @> ]
            |> List.iter (sb.AppendLine >> ignore)

        File.WriteAllText(path, sb.ToString(), Encoding.Latin1)

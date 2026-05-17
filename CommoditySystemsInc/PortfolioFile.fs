namespace CommoditySystemsInc

open System
open System.IO
open System.Text
open FParsec

module PortfolioFile =

    type Header =
        { FileVersion: int32
          PortfolioCount: int32 }

    let pentry<'a, 'u> (parser: Parser<'a, 'u>) (name: string) =
        parser .>> skipChar ' ' .>> skipString name <?> name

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
          // Underlying tradable symbol.
          Symbol: string
          // Used if Symbol is not present to identify market by MarketNumber.  One or the other must be present and
          // valid.
          IsStock: bool
          // The name of the Portfolio(logical Directory) in which the Document is to be written.  May not be omitted.
          PortfolioName: Directory
          // Designates the type of Document.
          ComputationMethod: ComputationMethod
          // Specifies method of detrending
          DetrendMethod: DetrendMethod
          // “True” to have open -> 1/open, high -> 1/low, low -> 1/high, close -> 1/close.
          Inverted: bool
          // Contains text of PostProcessing code.  Attribute Language should be provided.
          CustomPostProcessing: CustomPostProcessing
          // Specify the earliest date requested (-1 for as available).
          StartDate: DateOnly
          EndDate: DateOnly
          // Specifies format of Document.
          FileFormat: option<FileFormat>
          // Specify the character to be used when generated Ascii files ‘,’ by default.
          AsciiFileSeparator: option<char>
          // True if you want date to include century (1999 instead of 99).
          AsciiIncludesCentury: bool
          // Specifies the aggregation of the document.
          FilePeriod: Aggregation }

    type PutCall =
        | Put
        | Call

    type Strike = PutCall of uint

    type IncludesHistory =
        | HistoryHasBeenWritten
        | HistoryNotWanted
        | HistoryIsNeeded

    type StockDocument =
        { Document: Document
          // Delivery month for contract.
          Dydm: DateOnly
          // An identifier for the strike price P12000 for example.  Start with P or C for Put or Call, or use negative numbers for puts and positive numbers for calls.
          Strike: Strike }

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

    type PutCallRatioDocument =
        {
          // True to include the Cash contract as part of the group.
          IncludeCash: bool
          // A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
          ValidMonths: ValidMonths
          // The number of futures (including possibly cash) to include.
          NumOfFuturesToInclude: uint
          // Which day of the month to roll (31 for on-expiration.)
          DayOfMonthToRoll: DayOfMonthToRoll
          // How many months before the contract month to roll (0 for expiration month.)
          MonthsPriorToRoll: MonthsPriorToRoll
          // Indicates whether the contract prior to the current group should be written.  (Not guaranteed to be maintained.)
          IncludesHistory: IncludesHistory
          Document: Document }

    type PerpetualDocument =
        {
          // A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
          ValidMonths: ValidMonths
          // Forward time perspectiveForward time perspective
          MonthsAheadToViewMarket: uint
          // Which day of the month to roll (31 for on-expiration.)
          DayOfMonthToRoll: DayOfMonthToRoll
          // How many months before the contract month to roll (0 for expiration month.)
          MonthsPriorToRoll: MonthsPriorToRoll
          // True to use OI weighting rather than time remaining.
          OIWeighted: bool
          Document: Document }

    type BackAdjustDocument =
        {
          // A string of 12 characters see 4.1.2.8 Prop: ValidMonths for details.
          ValidMonths: ValidMonths
          // Which day of the month to roll (31 for on-expiration.)
          DayOfMonthToRoll: DayOfMonthToRoll
          // How many months before the contract month to roll (0 for expiration month.)
          MonthsPriorToRoll: MonthsPriorToRoll
          RollLogicType: RollLogicType
          RollWhenValue: RollWhenValue
          RollDeltaComputationType: RollDeltaComputationType
          // Specify the number of days of confirmation including the rolling day.  Must be at least 1.
          NumDaysConfirmation: uint32
          // True or 1 to begin with the earliest data and step day-by-day to the current day.  “False” or “0” to begin with the current contract and prepend earlier data.
          GenerateForward: bool
          // TODO: FIX THIS
          // Specify to force rolling before expiration.  Must be at least 1 day, if used.
          RollPriorToExpiration: bool
          Document: Document }

    type NearestFuture =
        {
          // TODO: Fix this
          // Specify which forward contract to select. Must be at least 1.  Using large numbers creates gaps.
          TargetForwardContract: uint32
          BackAdjustDocument: BackAdjustDocument }

    type GannDocument =
        { DeliveryMonthToView: Month
          DayOfMonthToRoll: DayOfMonthToRoll
          MonthsPriorToRoll: MonthsPriorToRoll }

    // When making weekly, monthly, quarterly, or annual Documents,
    // how are these fields to be treated.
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

    (* Specifies how to handle directory overflow situations for the
       CSIM, MS Format, and CSI format directories. *)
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

        member this.ToPortfolio: string =
            match this with
            | Date -> "D"
            | DeliveryNumber -> "N"
            | DeliveryAbbrev -> "A"
            | DeliveryCode -> "a"
            | ExpirationDate -> "X"
            | Symbol -> "S"
            | CsiNumber -> "#"
            | MarketName -> "M"
            | Exchange -> "E"
            | ContractSize -> "Z"
            | UnitsOfMeasure -> "/"
            | PointValue -> "P"
            | Open -> "O"
            | High -> "H"
            | Low -> "L"
            | Close -> "C"
            | UnadjustedClose -> "U"
            | ElectronicLast -> "e"
            | SplitAdjustedClose -> "q"
            | SplitDivAdjustedClose -> "Q"
            | SpotPrice -> "@"
            | CashPrice -> "$"
            | PriceChange -> "^"
            | PercentChange -> "%"
            | UnadjustedPercentChange -> "~"
            | ContractVolume -> "v"
            | TotalVolume -> "V"
            | UnadjustedVolume -> "W"
            | ContractOpenInterest -> "i"
            | TotalOpenInterest -> "I"
            | UnadjustedOpenInterest -> "j"
            | TradeStationOpenInterest -> "p"
            | PutCallVolRatio -> "r"
            | PutCallOIRatio -> "R"
            | NearestContracts n -> $"n{n}"
            | ExpiredRolloutContract -> "x"
            | AggregateHLDates -> "d"
            | Sector -> "s"
            | Industry -> "y"
            | Category -> "c"
            | IncludeIndicatorValues -> "*"
            | MarketCapK -> "0"
            | SharesOutK -> "1"
            | PriceEarningsRatio -> "2"
            | PriceEarningsGrowth -> "3"
            | DividendPerShare -> "4"
            | DividendGrowth -> "5"
            | DividendYield -> "6"
            | Dividends -> "7"
            | Splits -> "8"
            | DollarVolume -> "9"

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
          // Identifying Name visible to Users
          Name: string
          // Base directory used to store Documents.
          // Preferably starting with "c:\ua\files" if "c:\ua\" is where UA is installed.
          Directory: string
          // "True" to have all Back Adjust and Nth Nearest Futures result handled by the alternate back adjuster.
          // See http://www.csidata.com/ua/backadj.htm for more information
          UseAlterBackAdjust: bool
          // "True" if Nearest Futures Groups/Individual Futures Groups are supposed to delete the old contract when they
          // roll.
          DeleteExpiringNFG: bool
          // "True" if the Documents should have the Cash field computed.
          // This slows processing, and is often unneeded.
          FillInCashPrice: bool
          // "True" if Saturday data is desired.
          // Most software cannot handle Saturday data.
          IncludeSaturdays: bool
          // "True" to avoid negative series.
          // Proportionally adjusting is usually a better choice.
          RaiseNegBackAdjustSeries: bool
          AggregateAs: Aggregate
          // "True" to have adjustments made for unit of contract specification changes.
          ApplyCommodityAdjustments: bool
          // "True" to have stocks price and volume data adjusted for stock splits.
          ApplyStockSplitAdjustments: bool
          // "True" to have stocks price data adjusted for stock dividends and capital gains.
          ApplyStockDividendAdjustments: bool
          // "True" to have stock price dividends and capital gains adjusted proportionally rather than additively.
          // Slows processing.
          PropStockAdjustments: bool
          // "True" to have volume also adjusted proportionally for dividends and capital gains.
          // Must have PropStockAdjustments True for this to have an affect.
          PropStockVolumeAdjustments: bool
          // "True" to use the alternate character set for futures whose symbol is more than 2 characters.
          // This feature has become about useless as almost all futures have had to be remapped to obscure 2 character
          // symbols.
          Use2CharSymbol: bool
          // "True" to see charts and output prices as decimal equivalents rather than in the traded units.
          Decimalize: bool
          // When a series settles outside the daily range some software required the data to be "adjusted".
          CloseOutOfRangeAdjustmentMethod: AdjustmentMethod
          // "True" to rounds prices to the nearest tradable unit.
          // Adjusted data often doesn’t correspond to current contract specifications, and some software cannot handle
          // that.
          ForceToTick: bool
          // UseTradeableTick determines whether the settlement price should be rounded as per the exchange or the same
          // way as the other prices.
          UseTradeableTick: bool
          // "True" to have the high price (NAV+Load) replaced with the close price (NAV)
          CoverMutualFundHigh: bool
          // "True" to have the first record of each Ascii Document contain the names of the columns.
          // Very helpful to make your software robust.
          AsciiFilesHaveHeaderLine: bool
          // "True" to have data record on Holidays.
          FileOutputIncludeHolidays: bool
          FileOutputIncludeWeekends: bool
          // "True" to have the data record on the Holiday filled with the previous records' information.
          // Requires "FileOutputIncludeHolidays"="True".
          // "FileOutputTreatHolidayByCloseOnly" takes precedence over "FileOutputUsePreviousData".
          // TODO: Merge these
          FileOutputUsePreviousData: bool
          // "True" to have the data record on the Holiday filled with the previous records settlement prices only.
          // Requires "FileOutputIncludeHolidays"= "True".
          // "FileOutputTreatHolidayByCloseOnly" takes precedence over "FileOutputUsePreviousData".
          FileOutputTreatHolidayByCloseOnly: bool
          FileOutputUsePreviousWeekdayData: bool
          FileOutputTreatWeekendByCloseOnly: bool
          // "True" to have the Symbol replaced with the MarketNumber
          // in Ascii and Excel Documents.
          UseCsinumInsteadOfSymbolForStocks: bool
          // "True" to have Ascii files padded with spaces to form columns.
          // Not a good idea for robustness of your program.
          CsvFormColumns: bool
          CsvHasFinalLineFeed: bool
          // Specifies which columns to include in Ascii and Excel output.
          // See Portfolio -> Edit Portfolio for options.
          AsciiColumnMask: ColumnMask Set
          // Specifies what information is used to generate file names for Ascii and Excel output.
          // See Portfolio -> Edit Portfolio for options.
          AsciiFileName: FileName Set
          // CSIM and MS Format data records have a Volume and an Open Interest field.
          // Specify this attribute as "True" to use the contract values rather than the total values.
          CSIMFormatUseContractVOI: bool
          // "True" if the limit for the number of CSI format files per directory should be raised to 999 from 120.
          // Only very old software needs the directory to be limited to 120.
          CSIFormat999FilesPerDirectory: bool
          // "True" if the records in CSI format should have the total volume/open interest values overwritten by the
          // contract values.
          CSICopyContractVOIToTotal: bool
          // "True" if the records in CSI format should have the contract volume/open interest values overwritten by the
          // total values.
          CSICopyTotalVOIToContract: bool
          // Specify the minimum number of empty data records you wish to have at the end of CSI format Documents.
          // This is used by some analysis software which makes predictions/what-if scenarios.
          CSIFormatExtendedRecordCount: int
          // "True" to have Ascii files end in "Prn" rather than "csv".
          // Takes precedence to AsciiFilesEndInTxt.
          // TOOD: Fix this
          AsciiFilesEndInPrn: bool
          // "True" to have Ascii files end in "Txt" rather than "csv".
          // Has no effect if AsciiFilesEndInPrn is "True".
          AsciiFilesEndInTxt: bool
          // "True" to specify that the Document is to be written
          // and kept uptodate.
          AutoUpdate: bool
          CSIMFormatCascadeMethod: CascadeMethod
          CSIFormatCascadeMethod: CascadeMethod
          // "True" if weekly, monthly, quarterly, and annual Documents should end on the date of the last data available.
          // For a weekly file generated after the close on Tuesday, the records would be Friday, Friday, …, Friday,
          // Tuesday.
          // If not "True", all records are on the same day of the week.
          // Necessary for some software.
          // TODO: Merge these two fields
          AggregateDateAsLastRecord: bool
          // If "AggregateDateAsLastRecord" is not "True", then what day of the week should the aggregate data be assigned
          // to.
          AggregateDayOfWeekAs: AggregateDayOfWeek
          // "True" is decimal output Ascii/Excel files should be written with 8 decimal digits rather than the minimal
          // number of digits to express the quantity.
          AsciiFile_DisplayDecimalsWithMaximalPrecision: bool
          // "True" if the Total Volume and Open Interest are not needed.
          // Speeds processing.
          SkipTotalVolumeAndTotalOpenInterest: bool
          // Specifies what Charting Software the portfolio is associated with.
          VendorAssociation: option<VendorAssociation>
          MaximumFilledHolidayGapSize: int
          ReuseCSICSIMSlot: bool
          RaiseHighPriceByOneTickOnFlatDays: bool
          // TODO: -1 is none
          CustomStartDate: DateOnly option
          CustomStopDate: DateOnly option
          // TODO: investigate valid formats
          DateFormat: int
          // TODO: same here
          DateFormatSeparator: int
          // TODO: Discriminated union
          GenericContractNames: string
          // TODO: -1 for none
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
          // TODO: "" is none?
          InclusionList: option<string>
          // TODO: "" is none?
          ExclusionList: option<string>
          FillInPutCallRatios: bool
          // TODO: Whta is this?
          MinMetricHistoryID: int
          // TODO: -1 is none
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
          ExcelFile_UseXLSX_Format: bool }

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

    let pAggregate<'u> =
        pipe3
            (penumEntry<Aggregate, 'u> "AggregateVolAs")
            (penumEntry<Aggregate, 'u> "AggregateOiAs")
            (penumEntry<AggregateCash, 'u> "AggregateCashAs")
            (fun vol oi cash ->
                { Volume = vol
                  OpenInterest = oi
                  Cash = cash })

    let pPortfolio<'u> =
        parse {
            do! skipString "newportnewportnewportnewportnewportnewport"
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
            let! closeOutOfRangeAdjustmentMethod = pentry pbool "CloseOutOfRangeAdjustmentMethod"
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
            let! asciiColumnMask = None
            let! asciiFileName = None
            let! csimFormatUseContractVOI = pentry pbool "CSIMFormatUseContractVOI"
            let! csiFormat999FilesPerDirectory = pentry pbool "CSIFormat999FilesPerDirectory"
            let! csiCopyContractVOIToTotal = pentry pbool "CSICopyContractVOIToTotal"
            let! csiCopyTotalVOIToContract = pentry pbool "CSICopyTotalVOIToContract"
            let! csiFormatExtendedRecordCount = pentry pint32 "CSIFormatExtendedRecordCount"
            let! asciiFilesEndInPrn = pentry pbool "AsciiFilesEndInPrn"
            let! asciiFilesEndInTxt = pentry pbool "AsciiFilesEndInTxt"
            let! autoUpdate = pentry pbool "AutoUpdate"
            let! csimFormatCascadeMethod = pentry pbool "CSIMFormatCascadeMethod"
            let! csiFormatCascadeMethod = pentry pbool "CSIFormatCascadeMethod"
            let! aggregateDateAsLastRecord = pentry pbool "AggregateDateAsLastRecord"
            let! aggregateDayOfweekAs = None
            let! asciiFileDisplayDecimalsWithMaximalPrecision = None
            let! skipTotalVolumeAndTotalOpenInterest = pentry pbool "SkipTotalVolumeAndTotalOpenInterest"
            let! vendorAssociation = penumEntry<VendorAssociation> "VendorAssociation"
            let! maximumFilledHolidayGapSize = pentry pint32 "MaximumFilledHolidayGapSize"
            let! reuseCSICSIMSlot = pentry pbool "ReuseCSICSIMSlot"
            let! raiseHighPriceByOneTickOnFlatDays = pentry pbool "RaiseHighPriceByOneTickOnFlatDays"
            let! customStartDate = None
            let! customStopDate = None
            let! dateFormat = None
            let! dateFormatSeparator = None
            let! genericContractNames = None
            let! customYears = None
            let! asciiFileUseQuotes = pentry pbool "AsciiFile_UseQuotes"
            let! applySplitOnDateAfterReport = pentry pbool "ApplySplitOnDateAfterReport"
            let! applyDividendOnDateAfterReport = pentry pbool "ApplyDividendOnDateAfterReport"
            let! excelFileUseDateFormat = pentry pbool "ExcelFile_UseDateFormat"
            let! autoCorrect = pentry pbool "AutoCorrect"
            let! transferFloorOpenToElectronic = pentry pbool "TransferFloorOpenToElectronic"
            let! applyCommodityAdjustmentsToUnadjustedClose = pentry pbool "ApplyCommodityAdjustmentsToUnadjustedClose"
            let! fractionalDelineator = pentry pbool "FractionalDelineator"
            let! useSymbolLinks = pentry pbool "UseSymbolLinks"
            let! aggregateDateAsLastDayOfPeriod = pentry pbool "AggregateDateAsLastDayOfPeriod"
            let! currencySelection = pentry pbool "CurrencySelection"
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
            let! csiCSIMMetastockHandleHolidayAs = pentry pbool "CSI_CSIM_Metastock_HandleHolidayAs"
            let! multiplyVolumeLots = pentry pbool "MultiplyVolumeLots"
            let! useExchangeSymbol = pentry pbool "UseExchangeSymbol"
            let! activelyManageDaily = pentry pbool "ActivelyManageDaily"
            let! aggregateLastDateAsAvailable = pentry pbool "AggregateLastDateAsAvailable"
            let! skipCashDyDm = pentry pbool "SkipCashDyDm"
            let! useStandardAscii = pentry pbool "UseStandardASCII"
            let! useStockInfoFile = pentry pbool "UseStockInfoFile"
            let! inclusionList = None
            let! exclusionList = None
            let! fillInPutCallRatios = pentry pbool "FillInPutCallRatios"
            let! minMetricHistoryId = None
            let! customTradingDays = None
            let! AsciiFilesHaveMarketSpecFile = pentry pbool "AsciiFilesHaveMarketSpecFile"
            let! AggregateDateAsLastTradingDayOfPeriod = pentry pbool "AggregateDateAsLastTradingDayOfPeriod"
            let! AsciiFilesEndInTSV = pentry pbool "AsciiFilesEndInTSV"
            let! UseUpperCaseExtension = pentry pbool "UseUpperCaseExtension"
            let! RestrictSpecialStockColumns = pentry pbool "RestrictSpecialStockColumns"
            let! SkipExcelCorrections = pentry pbool "SkipExcelCorrections"
            let! QuarterlyMonthsIndex = pentry pbool "QuarterlyMonthsIndex"
            let! SemiannualMonthsIndex = pentry pbool "SemiannualMonthsIndex"
            let! YearlyMonthIndex = pentry pbool "YearlyMonthIndex"
            let! Use3CharSymbol = pentry pbool "Use3CharSymbol"
            let! AppendHolidayRecords = pentry pbool "AppendHolidayRecords"
            let! AsciiFilesHaveHeaderDescriptionLine = pentry pbool "AsciiFilesHaveHeaderDescriptionLine"
            let! AsciiFilesHavePostProcessChar = pentry pbool "AsciiFilesHavePostProcessChar"
            let! ExcelFile_UseXLSX_Format = pentry pbool "ExcelFile_UseXLSX_Format"
            return! pAggregate
        }

    let pPortfolioFile = pHeader

    let parseFactSheet (path: string) =
        let string = File.ReadAllText(path, Encoding.Latin1)
        runParserOnString pPortfolioFile () path string

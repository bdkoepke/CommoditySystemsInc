module Document

open System
open System.Text
open FParsec
open Parsers
open Writers

type Directory = string

type ComputationMethod =
    | Contract = 0
    | Stock = 1
    | IFG = 2
    | NearestContracts = 3
    | Perpetual = -1
    | OIPerpetual = -5
    | NearestFuture = -2
    | BackAdjusted = -3
    | BackAdjust = -6
    | Gann = -4
    | PutCallRatio = -7

type DetrendMethod =
    | DetrendBySecondContract = 0
    | NotDetrended = 1
    | DetrendBySecondDay = 2

type CustomPostProcessing =
    | Unknown_Language = 0
    | VBScript_Language = 1
    | PerlScript_Language = 2
    | Perl_Language = 3
    | JScript_Language = 4
    | AnyLanguage_Language = 5

type FileFormat =
    | CSI = 0
    | CSIM = 1
    | Ascii = 2
    | ``MS Format`` = 3
    | Excel = 4

type Aggregation =
    | Daily = 0
    | Weekly = 1
    | Monthly = 2
    | Semiannually = 3
    | Yearly = 4

module StockDocument =
    type PutCall =
        | Put
        | Call

    type Strike = PutCall * uint

type StockAdjustment =
    {
        ApplyStockSplitAdjustments: bool
        ApplySplitOnDateAfterReport: bool
        ApplyDividendOnDateAfterReport: bool
        ApplyStockDividendAdjustments: bool
        PropStockAdjustments: bool
        PropStockVolumeAdjustments: bool
    }

    static member Parse: Parser<StockAdjustment, 'u> =
        parse {
            let! v1 = pentry pbool "ApplyStockSplitAdjustments"
            let! v2 = pentry pbool "ApplySplitOnDateAfterReport"
            let! v3 = pentry pbool "ApplyDividendOnDateAfterReport"
            let! v4 = pentry pbool "ApplyStockDividendAdjustments"
            let! v5 = pentry pbool "PropStockAdjustments"
            let! v6 = pentry pbool "PropStockVolumeAdjustments"

            return
                {
                    ApplyStockSplitAdjustments = v1
                    ApplySplitOnDateAfterReport = v2
                    ApplyDividendOnDateAfterReport = v3
                    ApplyStockDividendAdjustments = v4
                    PropStockAdjustments = v5
                    PropStockVolumeAdjustments = v6
                }
        }

    member this.Write(sb: StringBuilder) =
        sb
            .AppendLine(wbool <@ this.ApplyStockSplitAdjustments @>)
            .AppendLine(wbool <@ this.ApplySplitOnDateAfterReport @>)
            .AppendLine(wbool <@ this.ApplyDividendOnDateAfterReport @>)
            .AppendLine(wbool <@ this.ApplyStockDividendAdjustments @>)
            .AppendLine(wbool <@ this.PropStockAdjustments @>)
            .AppendLine(wbool <@ this.PropStockVolumeAdjustments @>)

type Document =
    {
        /// Underlying tradable symbol.
        Symbol: string
        /// Used if Symbol is not present to identify market by MarketNumber.  One or the other must be present and
        /// valid.
        CsiNum: int
        /// "True" is the tradable is listed in the Stock database rather than as a Future.
        /// There are some Cash series in each.
        IsStock: bool
        /// The name of the Portfolio(logical Directory) in which the Document is to be written.  May not be omitted.
        PortfolioName: Directory
        PortfolioIndex: int
        /// Designates the type of Document.
        ComputationMethod: ComputationMethod
        /// Specifies method of detrending
        DetrendMethod: DetrendMethod
        /// “True” to have open -> 1/open, high -> 1/low, low -> 1/high, close -> 1/close.
        Inverted: bool
        /// Contains text of PostProcessing code.  Attribute Language should be provided.
        CustomPostProcessing: CustomPostProcessing
        CustomPostProcessingText: string
        CustomPostProcessingLanguageId: int
        CustomPostProcessingStudyId: int
        UpdateWithInternetPrices: bool
        /// Specify the earliest date requested (-1 for as available).
        StartDate: option<DateOnly>
        ExtendStartDateAsDataIsAvailable: bool
        EndDate: option<DateOnly>
        ExtendEndDateAsDataIsAvailable: bool
        /// Specifies format of Document.
        FileFormat: FileFormat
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

    static member ParseHeader: Parser<Document, 'u> =
        parse {
            do! spaces >>. skipString "newnewnewnewnewnewnewnewnewnewnew"
            let! computationMethod = penumEntry<ComputationMethod, 'u> "Computation Method"
            let! csiNum = pentry pint32 "csinum"
            let! isStock = pentry pbool "IsStock"
            let! detrendMethod = penumEntry<DetrendMethod, 'u> "detrendMethod"
            let! inverted = pentry pbool "Inverted"

            let! customPostProcessing =
                penumEntry<CustomPostProcessing, 'u> "CustomPostProcessing"

            let! customPostProcessingText = pentry anyQuotedString "CustomPostProcessingText"
            let! customPostProcessingLanguageId = pentry pint32 "CustomPostProcessing_LanguageId"
            let! customPostProcessingStudyId = pentry pint32 "CustomPostProcessing_StudyId"
            let! updateWithInternetPrices = pentry pbool "UpdateWithInternetPrices"

            return
                {
                    Symbol = ""
                    CsiNum = csiNum
                    IsStock = isStock
                    PortfolioName = ""
                    PortfolioIndex = 0
                    ComputationMethod = computationMethod
                    DetrendMethod = detrendMethod
                    Inverted = inverted
                    CustomPostProcessing = customPostProcessing
                    CustomPostProcessingText = customPostProcessingText
                    CustomPostProcessingLanguageId = customPostProcessingLanguageId
                    CustomPostProcessingStudyId = customPostProcessingStudyId
                    UpdateWithInternetPrices = updateWithInternetPrices
                    StartDate = None
                    ExtendStartDateAsDataIsAvailable = false
                    EndDate = None
                    ExtendEndDateAsDataIsAvailable = false
                    FileFormat = enum<FileFormat> 0
                    AsciiFileSeparator = ""
                    AsciiIncludesCentury = ""
                    FilePeriod = 0
                    HasValidHistory = false
                    CurrentContract = 0
                    PreviousContract = 0
                    LastNFGContract = 0
                    LastRollDate = 0
                    AutoChart = false
                    FutureDays = 0
                    ODBCAlias = ""
                    ODBCParms = ""
                }
        }

    static member ParseFooter(header: Document) : Parser<Document, 'u> =
        parse {
            let! extendStartDateAsDataIsAvailable =
                pentry pbool "ExtendStartDateAsDataIsAvailable"

            let! loadStartDate = pentry pdateOnlyOption "LoadStartDate"
            let! extendEndDateAsDataIsAvailable = pentry pbool "ExtendEndDateAsDataIsAvailable"
            let! loadEndDate = pentry pdateOnlyOption "LoadEndDate"
            let! hasValidHistory = pentry pbool "HasValidHistory"
            let! currentContract = pentry pint32 "CurrentContract"
            let! previousContract = pentry pint32 "PreviousContract"
            let! lastNFGContract = pentry pint32 "LastNFGContract"
            let! lastRollDate = pentry pint32 "LastRollDate"
            let! portfolioIndex = pentry pint32 "PortfolioIndex"
            let! fileFormatDoc = penumEntry<FileFormat, 'u> "fileFormat"
            let! asciiFileSeparator = pentry anyQuotedString "AsciiFileSeparator"
            let! asciiIncludesCentury = pentry anyQuotedString "AsciiIncludesCentury"
            let! filePeriodDoc = pentry pint32 "filePeriod"
            let! autoChart = pentry pbool "AutoChart"
            let! futureDays = pentry pint32 "FutureDays"
            let! odbcAlias = pentry anyQuotedString "ODBCAlias"
            let! odbcParms = pentry anyQuotedString "ODBCParms"

            return
                { header with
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
                    PortfolioIndex = portfolioIndex
                    AutoChart = autoChart
                    FutureDays = futureDays
                    ODBCAlias = odbcAlias
                    ODBCParms = odbcParms
                }
        }

    static member Parse: Parser<Document, 'u> =
        parse {
            let! header = Document.ParseHeader

            if header.ComputationMethod = ComputationMethod.Perpetual then
                let! _ = pentry pbool "IncludeCash"
                let! _ = pentry anyQuotedString "ValidMonths"
                let! _ = pentry pint32 "NumOfFuturesToInclude"
                let! _ = pentry pint32 "DayOfMonthToRoll"
                let! _ = pentry pint32 "MonthsPriorToRoll"
                let! _ = pentry pint32 "IncludesHistory"
                return! Document.ParseFooter header
            else
                let! _ = pentry pint32 "dydm"
                let! _ = pentry pint32 "strike"
                let! _ = pentry pint32 "Rank"

                if header.IsStock then
                    let! _ = StockAdjustment.Parse
                    return! Document.ParseFooter header
                else
                    return! Document.ParseFooter header
        }

    member this.WriteHeader(sb: StringBuilder) =
        sb
            .AppendLine("newnewnewnewnewnewnewnewnewnewnew")
            .AppendLine(wenumL "Computation Method" this.ComputationMethod)
            .AppendLine(Primitives.wentity "csinum" this.CsiNum)
            .AppendLine(wbool <@ this.IsStock @>)
            .AppendLine(wenumL "detrendMethod" this.DetrendMethod)
            .AppendLine(wbool <@ this.Inverted @>)
            .AppendLine(wenumL "CustomPostProcessing" this.CustomPostProcessing)
            .AppendLine(wquoted <@ this.CustomPostProcessingText @>)
            .AppendLine(Primitives.wentity "CustomPostProcessing_LanguageId" this.CustomPostProcessingLanguageId)
            .AppendLine(Primitives.wentity "CustomPostProcessing_StudyId" this.CustomPostProcessingStudyId)
            .AppendLine(wbool <@ this.UpdateWithInternetPrices @>)

    member this.WriteFooter(sb: StringBuilder) =
        sb
            .AppendLine(wbool <@ this.ExtendStartDateAsDataIsAvailable @>)
            .AppendLine(Primitives.wentity "LoadStartDate" (Primitives.wdateOnlyOption this.StartDate))
            .AppendLine(wbool <@ this.ExtendEndDateAsDataIsAvailable @>)
            .AppendLine(Primitives.wentity "LoadEndDate" (Primitives.wdateOnlyOption this.EndDate))
            .AppendLine(wbool <@ this.HasValidHistory @>)
            .AppendLine(wint <@ this.CurrentContract @>)
            .AppendLine(wint <@ this.PreviousContract @>)
            .AppendLine(wint <@ this.LastNFGContract @>)
            .AppendLine(wint <@ this.LastRollDate @>)
            .AppendLine(wint <@ this.PortfolioIndex @>)
            .AppendLine(wenumL "fileFormat" this.FileFormat)
            .AppendLine(wquoted <@ this.AsciiFileSeparator @>)
            .AppendLine(wquoted <@ this.AsciiIncludesCentury @>)
            .AppendLine(Primitives.wentity "filePeriod" this.FilePeriod)
            .AppendLine(wbool <@ this.AutoChart @>)
            .AppendLine(wint <@ this.FutureDays @>)
            .AppendLine(wquoted <@ this.ODBCAlias @>)
            .AppendLine(wquoted <@ this.ODBCParms @>)

    member this.Write(sb: StringBuilder) =
        this.WriteHeader(sb) |> ignore

        if this.ComputationMethod = ComputationMethod.Perpetual then
            sb
                .AppendLine(Primitives.wentity "IncludeCash" "0")
                .AppendLine(Primitives.wentity "ValidMonths" "\"\"")
                .AppendLine(Primitives.wentity "NumOfFuturesToInclude" "0")
                .AppendLine(Primitives.wentity "DayOfMonthToRoll" "31")
                .AppendLine(Primitives.wentity "MonthsPriorToRoll" "0")
                .AppendLine(Primitives.wentity "IncludesHistory" "1")
            |> ignore
        else
            sb
                .AppendLine(Primitives.wentity "dydm" "-1")
                .AppendLine(Primitives.wentity "strike" "0")
                .AppendLine(Primitives.wentity "Rank" "0")
            |> ignore

            if this.IsStock then
                sb
                    .AppendLine(Primitives.wentity "ApplyStockSplitAdjustments" "0")
                    .AppendLine(Primitives.wentity "ApplySplitOnDateAfterReport" "0")
                    .AppendLine(Primitives.wentity "ApplyDividendOnDateAfterReport" "0")
                    .AppendLine(Primitives.wentity "ApplyStockDividendAdjustments" "0")
                    .AppendLine(Primitives.wentity "PropStockAdjustments" "0")
                    .AppendLine(Primitives.wentity "PropStockVolumeAdjustments" "0")
                |> ignore

        this.WriteFooter sb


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

    static member Parse: Parser<StockDocument, 'u> =
        parse {
            let! header = Document.ParseHeader
            let! dydm = pentry pint32 "dydm"
            let! strike = pentry pint32 "strike"
            let! rank = pentry pint32 "Rank"

            let! stockAdjustment =
                if header.IsStock then
                    StockAdjustment.Parse |>> Some
                else
                    preturn None

            let! doc = Document.ParseFooter header

            return
                {
                    Document = doc
                    Dydm = dydm
                    Strike = strike
                    Rank = rank
                    StockAdjustment = stockAdjustment
                }
        }

    member this.Write(sb: StringBuilder) =
        this.Document.WriteHeader(sb) |> ignore

        sb
            .AppendLine(Primitives.wentity "dydm" (string this.Dydm))
            .AppendLine(Primitives.wentity "strike" (string this.Strike))
            .AppendLine(Primitives.wentity "Rank" (string this.Rank))
        |> ignore

        match this.StockAdjustment with
        | Some sa -> sa.Write sb |> ignore
        | None -> ()

        this.Document.WriteFooter sb

module DerivativeDocument =
    type DayOfMonthToRoll =
        | OnExpiration
        | DayOfMonth of uint

        static member Parse: Parser<DayOfMonthToRoll, 'u> =
            pint32 |>> (fun d -> if d = 31 then OnExpiration else DayOfMonth(uint d))

        member this.Write() =
            match this with
            | OnExpiration -> "31"
            | DayOfMonth d -> string d

    type MonthsPriorToRoll =
        | OnExpiration
        | MonthOfRoll of uint

        static member Parse: Parser<MonthsPriorToRoll, 'u> =
            pint32 |>> (fun m -> if m = 0 then OnExpiration else MonthOfRoll(uint m))

        member this.Write() =
            match this with
            | OnExpiration -> "0"
            | MonthOfRoll m -> string m

    type ValidMonths = ValidMonths of string

module PutCallRatioDocument =
    type IncludesHistory =
        | HistoryHasBeenWritten
        | HistoryNotWanted
        | HistoryIsNeeded

        static member Parse: Parser<IncludesHistory, 'u> =
            pint32
            |>> (function
            | 0 -> HistoryHasBeenWritten
            | 1 -> HistoryNotWanted
            | 2 -> HistoryIsNeeded
            | _ -> HistoryNotWanted)

        member this.Write() =
            match this with
            | HistoryHasBeenWritten -> "0"
            | HistoryNotWanted -> "1"
            | HistoryIsNeeded -> "2"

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

    static member Parse: Parser<PutCallRatioDocument, 'u> =
        parse {
            let! header = Document.ParseHeader
            let! includeCash = pentry pbool "IncludeCash"
            let! validMonths = pentry anyQuotedString "ValidMonths"
            let! numOfFuturesToInclude = pentry pint32 "NumOfFuturesToInclude"

            let! dayOfMonthToRoll =
                pentry DerivativeDocument.DayOfMonthToRoll.Parse "DayOfMonthToRoll"

            let! monthsPriorToRoll =
                pentry DerivativeDocument.MonthsPriorToRoll.Parse "MonthsPriorToRoll"

            let! includesHistory =
                pentry PutCallRatioDocument.IncludesHistory.Parse "IncludesHistory"

            let! doc = Document.ParseFooter header

            return
                {
                    Document = doc
                    IncludeCash = includeCash
                    ValidMonths = DerivativeDocument.ValidMonths validMonths
                    NumOfFuturesToInclude = uint numOfFuturesToInclude
                    DayOfMonthToRoll = dayOfMonthToRoll
                    MonthsPriorToRoll = monthsPriorToRoll
                    IncludesHistory = includesHistory
                }
        }

    member this.Write(sb: StringBuilder) =
        this.Document.WriteHeader(sb) |> ignore
        sb.AppendLine(wbool <@ this.IncludeCash @>) |> ignore
        let (DerivativeDocument.ValidMonths vm) = this.ValidMonths

        sb
            .AppendLine(Primitives.wentity "ValidMonths" (Primitives.wquoted vm))
            .AppendLine(Primitives.wentity "NumOfFuturesToInclude" (string this.NumOfFuturesToInclude))
            .AppendLine(Primitives.wentity "DayOfMonthToRoll" (this.DayOfMonthToRoll.Write()))
            .AppendLine(Primitives.wentity "MonthsPriorToRoll" (this.MonthsPriorToRoll.Write()))
            .AppendLine(Primitives.wentity "IncludesHistory" (this.IncludesHistory.Write()))
        |> ignore

        this.Document.WriteFooter sb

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

    static member Parse: Parser<PerpetualDocument, 'u> =
        parse {
            let! header = Document.ParseHeader
            let! validMonths = pentry anyQuotedString "ValidMonths"
            let! monthsAheadToViewMarket = pentry (pint32 |>> uint) "MonthsAheadToViewMarket"

            let! dayOfMonthToRoll =
                pentry DerivativeDocument.DayOfMonthToRoll.Parse "DayOfMonthToRoll"

            let! monthsPriorToRoll =
                pentry DerivativeDocument.MonthsPriorToRoll.Parse "MonthsPriorToRoll"

            let! oiWeighted = pentry pbool "OIWeighted"
            let! doc = Document.ParseFooter header

            return
                {
                    Document = doc
                    ValidMonths = DerivativeDocument.ValidMonths validMonths
                    MonthsAheadToViewMarket = monthsAheadToViewMarket
                    DayOfMonthToRoll = dayOfMonthToRoll
                    MonthsPriorToRoll = monthsPriorToRoll
                    OIWeighted = oiWeighted
                }
        }

    member this.Write(sb: StringBuilder) =
        this.Document.WriteHeader(sb) |> ignore
        let (DerivativeDocument.ValidMonths vm) = this.ValidMonths

        sb
            .AppendLine(Primitives.wentity "ValidMonths" (Primitives.wquoted vm))
            .AppendLine(Primitives.wentity "MonthsAheadToViewMarket" (string this.MonthsAheadToViewMarket))
            .AppendLine(Primitives.wentity "DayOfMonthToRoll" (this.DayOfMonthToRoll.Write()))
            .AppendLine(Primitives.wentity "MonthsPriorToRoll" (this.MonthsPriorToRoll.Write()))
            .AppendLine(wbool <@ this.OIWeighted @>)
        |> ignore

        this.Document.WriteFooter sb

module BackAdjustDocument =
    type RollLogicType =
        | RollOnDaysBeforeExpiryType
        | RollOnDayRelativeToEndOfMonthType
        | RollOnDayRelativeToStartOfMonthType
        | RollOnOpenInterestAndVolumeType
        | RollOnOpenInterestOrVolumeType
        | RollOnVolumeType
        | RollOnOpenInterestType

        static member Parse: Parser<RollLogicType, 'u> =
            pint32
            |>> (function
            | 0 -> RollOnDaysBeforeExpiryType
            | 1 -> RollOnDayRelativeToEndOfMonthType
            | 2 -> RollOnDayRelativeToStartOfMonthType
            | 3 -> RollOnOpenInterestAndVolumeType
            | 4 -> RollOnOpenInterestOrVolumeType
            | 5 -> RollOnVolumeType
            | 6 -> RollOnOpenInterestType
            | _ -> RollOnDaysBeforeExpiryType)

        member this.Write() =
            match this with
            | RollOnDaysBeforeExpiryType -> "0"
            | RollOnDayRelativeToEndOfMonthType -> "1"
            | RollOnDayRelativeToStartOfMonthType -> "2"
            | RollOnOpenInterestAndVolumeType -> "3"
            | RollOnOpenInterestOrVolumeType -> "4"
            | RollOnVolumeType -> "5"
            | RollOnOpenInterestType -> "6"

    type RollWhenValue =
        | RollWhen_ReportedErrValue
        | RollWhen_Known
        | RollWhen_Reported
        | RollWhen_Anticipated

        static member Parse: Parser<RollWhenValue, 'u> =
            pint32
            |>> (function
            | 0 -> RollWhen_ReportedErrValue
            | 1 -> RollWhen_Known
            | 2 -> RollWhen_Reported
            | 3 -> RollWhen_Anticipated
            | _ -> RollWhen_ReportedErrValue)

        member this.Write() =
            match this with
            | RollWhen_ReportedErrValue -> "0"
            | RollWhen_Known -> "1"
            | RollWhen_Reported -> "2"
            | RollWhen_Anticipated -> "3"

    type RollDeltaComputationType =
        | ZeroRollDelta
        | OpenToOpenRollDelta
        | CloseToCloseRollDelta
        | CloseToOpenRollDelta
        | CloseToOpenOldGapRollDelta
        | CloseToOpenNewGapRollDelta

        static member Parse: Parser<RollDeltaComputationType, 'u> =
            pint32
            |>> (function
            | 0 -> ZeroRollDelta
            | 1 -> OpenToOpenRollDelta
            | 2 -> CloseToCloseRollDelta
            | 3 -> CloseToOpenRollDelta
            | 4 -> CloseToOpenOldGapRollDelta
            | 5 -> CloseToOpenNewGapRollDelta
            | _ -> ZeroRollDelta)

        member this.Write() =
            match this with
            | ZeroRollDelta -> "0"
            | OpenToOpenRollDelta -> "1"
            | CloseToCloseRollDelta -> "2"
            | CloseToOpenRollDelta -> "3"
            | CloseToOpenOldGapRollDelta -> "4"
            | CloseToOpenNewGapRollDelta -> "5"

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

    static member Parse: Parser<BackAdjustDocument, 'u> =
        parse {
            let! header = Document.ParseHeader
            let! validMonths = pentry anyQuotedString "ValidMonths"

            let! dayOfMonthToRoll =
                pentry DerivativeDocument.DayOfMonthToRoll.Parse "DayOfMonthToRoll"

            let! monthsPriorToRoll =
                pentry DerivativeDocument.MonthsPriorToRoll.Parse "MonthsPriorToRoll"

            let! rollLogicType = pentry BackAdjustDocument.RollLogicType.Parse "RollLogicType"
            let! rollWhenValue = pentry BackAdjustDocument.RollWhenValue.Parse "RollWhenValue"

            let! rollDeltaComputationType =
                pentry BackAdjustDocument.RollDeltaComputationType.Parse "RollDeltaComputationType"

            let! numDaysConfirmation = pentry (pint32 |>> uint32) "NumDaysConfirmation"
            let! generateForward = pentry pbool "GenerateForward"
            let! rollPriorToExpiration = pentry pbool "RollPriorToExpiration"
            let! doc = Document.ParseFooter header

            return
                {
                    Document = doc
                    ValidMonths = DerivativeDocument.ValidMonths validMonths
                    DayOfMonthToRoll = dayOfMonthToRoll
                    MonthsPriorToRoll = monthsPriorToRoll
                    RollLogicType = rollLogicType
                    RollWhenValue = rollWhenValue
                    RollDeltaComputationType = rollDeltaComputationType
                    NumDaysConfirmation = numDaysConfirmation
                    GenerateForward = generateForward
                    RollPriorToExpiration = rollPriorToExpiration
                }
        }

    member this.Write(sb: StringBuilder) =
        this.Document.WriteHeader(sb) |> ignore
        let (DerivativeDocument.ValidMonths vm) = this.ValidMonths

        sb
            .AppendLine(Primitives.wentity "ValidMonths" (Primitives.wquoted vm))
            .AppendLine(Primitives.wentity "DayOfMonthToRoll" (this.DayOfMonthToRoll.Write()))
            .AppendLine(Primitives.wentity "MonthsPriorToRoll" (this.MonthsPriorToRoll.Write()))
            .AppendLine(Primitives.wentity "RollLogicType" (this.RollLogicType.Write()))
            .AppendLine(Primitives.wentity "RollWhenValue" (this.RollWhenValue.Write()))
            .AppendLine(Primitives.wentity "RollDeltaComputationType" (this.RollDeltaComputationType.Write()))
            .AppendLine(Primitives.wentity "NumDaysConfirmation" (string this.NumDaysConfirmation))
            .AppendLine(wbool <@ this.GenerateForward @>)
            .AppendLine(wbool <@ this.RollPriorToExpiration @>)
        |> ignore

        this.Document.WriteFooter sb

type NearestFutureDocument =
    {
        Document: Document
        /// TODO: Fix this
        /// Specify which forward contract to select. Must be at least 1.  Using large numbers creates gaps.
        TargetForwardContract: uint32
        BackAdjustDocument: BackAdjustDocument
    }

    static member Parse: Parser<NearestFutureDocument, 'u> =
        parse {
            let! header = Document.ParseHeader
            let! targetForwardContract = pentry (pint32 |>> uint32) "TargetForwardContract"

            let! backAdjust =
                Document.ParseFooter header
                >>= (fun d ->
                    preturn
                        {
                            Document = d
                            ValidMonths = DerivativeDocument.ValidMonths ""
                            DayOfMonthToRoll = DerivativeDocument.DayOfMonthToRoll.OnExpiration
                            MonthsPriorToRoll = DerivativeDocument.MonthsPriorToRoll.OnExpiration
                            RollLogicType = BackAdjustDocument.RollLogicType.RollOnDaysBeforeExpiryType
                            RollWhenValue = BackAdjustDocument.RollWhenValue.RollWhen_Known
                            RollDeltaComputationType = BackAdjustDocument.RollDeltaComputationType.ZeroRollDelta
                            NumDaysConfirmation = 1u
                            GenerateForward = false
                            RollPriorToExpiration = false
                        }) // Placeholder

            return
                {
                    Document = header
                    TargetForwardContract = targetForwardContract
                    BackAdjustDocument = backAdjust
                }
        }

    member this.Write(sb: StringBuilder) =
        this.Document.WriteHeader(sb) |> ignore

        sb.AppendLine(Primitives.wentity "TargetForwardContract" (string this.TargetForwardContract))
        |> ignore

        this.BackAdjustDocument.Write(sb) |> ignore
        this.Document.WriteFooter sb |> ignore
        sb

module GannDocument =
    type Month = Month of uint

type GannDocument =
    {
        Document: Document
        DeliveryMonthToView: GannDocument.Month
        DayOfMonthToRoll: DerivativeDocument.DayOfMonthToRoll
        MonthsPriorToRoll: DerivativeDocument.MonthsPriorToRoll
    }

    static member Parse: Parser<GannDocument, 'u> =
        parse {
            let! header = Document.ParseHeader
            let! month = pentry (pint32 |>> (uint >> GannDocument.Month)) "DeliveryMonthToView"

            let! dayOfMonthToRoll =
                pentry DerivativeDocument.DayOfMonthToRoll.Parse "DayOfMonthToRoll"

            let! monthsPriorToRoll =
                pentry DerivativeDocument.MonthsPriorToRoll.Parse "MonthsPriorToRoll"

            let! doc = Document.ParseFooter header

            return
                {
                    Document = doc
                    DeliveryMonthToView = month
                    DayOfMonthToRoll = dayOfMonthToRoll
                    MonthsPriorToRoll = monthsPriorToRoll
                }
        }

    member this.Write(sb: StringBuilder) =
        this.Document.WriteHeader(sb) |> ignore
        let (GannDocument.Month m) = this.DeliveryMonthToView

        sb
            .AppendLine(Primitives.wentity "DeliveryMonthToView" (string m))
            .AppendLine(Primitives.wentity "DayOfMonthToRoll" (this.DayOfMonthToRoll.Write()))
            .AppendLine(Primitives.wentity "MonthsPriorToRoll" (this.MonthsPriorToRoll.Write()))
        |> ignore

        this.Document.WriteFooter sb


type PortfolioDocument =
    | Stock of StockDocument
    | PutCallRatio of PutCallRatioDocument
    | Perpetual of PerpetualDocument
    | NearestFuture of NearestFutureDocument
    | BackAdjusted of BackAdjustDocument
    | Gann of GannDocument

    static member Parse: Parser<PortfolioDocument, 'u> =
        (lookAhead (
            spaces
            >>. skipString "newnewnewnewnewnewnewnewnewnewnew"
            >>. pentry pint32 "Computation Method"
        ))
        >>= fun method ->
            match enum<ComputationMethod> method with
            | ComputationMethod.Perpetual -> PutCallRatioDocument.Parse |>> PutCallRatio
            | ComputationMethod.BackAdjusted -> StockDocument.Parse |>> Stock
            | ComputationMethod.Gann -> GannDocument.Parse |>> Gann
            | ComputationMethod.NearestFuture -> NearestFutureDocument.Parse |>> NearestFuture
            | ComputationMethod.OIPerpetual -> PerpetualDocument.Parse |>> Perpetual
            | _ -> StockDocument.Parse |>> Stock

    member this.Write(sb: StringBuilder) =
        match this with
        | Stock s -> s.Write sb
        | PutCallRatio p -> p.Write sb
        | Perpetual p -> p.Write sb
        | NearestFuture n -> n.Write sb
        | BackAdjusted b -> b.Write sb
        | Gann g -> g.Write sb

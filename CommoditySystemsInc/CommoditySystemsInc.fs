namespace CommoditySystemsInc

open System
open System.IO
open System.Text
open FParsec

[<Struct>]
type HeaderRecord =
    { VersionNumber: uint16
      RecordLength: uint16 }

type FreeFlag =
    | Free
    | Inactive
    | Active

type Currency = string
type SectorCode = string
type IndustryCode = string
type Exchange = string
type CVF = string
type StrikeDivide = char

type ConversionFactor =
    { CVF: CVF
      SwitchDate: DateOnly option (* TODO: Is this optional? *)
      PreSwitchCVF: CVF }

type SymbolMaster =
    { OldSymbol: string
      Name: string
      Unused: string
      Symbol: string
      SectorCode: SectorCode
      IndustryCode: IndustryCode
      Exchange: Exchange }

type Quarterly<'u> =
    { OneQuarterAgo: 'u
      TwoQuartersAgo: 'u
      ThreeQuartersAgo: 'u
      FourQuartersAgo: 'u }

type QuarterlyFundamental =
    { EarningsPerShare: Quarterly<float32 option> }

type BasicFundamental =
    { EarningsPerShare: float32 option
      PercentageOfSharesHeldByInstitutions: float32 option
      StockBeta: float32 option
      DividendYield: float32 option
      PriceEarningsRatio: float32 option }

type FiveYearFundamental =
    { RevenueGrowth: float32 option
      PEAverage: float32 option
      DividendGrowth: float32 option
      IncomeGrowth: float32 option
      EarningsPerShare: float32 option }

type AnnualFundamental =
    { EarningsPerShare: float32 option
      NetIncome: float32 option
      OperatingRevenue: float32 option }

type StudyFundamental =
    { TenDayBreakout: float32 option
      BollingerBands: float32 option }

(* TODO: Tighten this up, make it optional *)
type FundamentalData =
    { Basic: BasicFundamental
      Quarterly: QuarterlyFundamental
      Annual: AnnualFundamental
      FiveYear: FiveYearFundamental
      Study: StudyFundamental }

type StockOption =
    { CVF: CVF option
      StrikeDivide: StrikeDivide option
      StartDate: DateOnly option }

type Stock =
    { CsiNum: uint32
      SymbolMaster: SymbolMaster
      Currency: Currency
      ConversionFactor: ConversionFactor
      StockOption: StockOption option
      FundamentalData: FundamentalData option
      OutstandingShares: uint32 option
      NumberOfInstitutionalShareHolders: uint32 option }

and AnyStock =
    { Stock: Stock
      StartDate: DateOnly option
      StopDate: DateOnly option
      Reserved: char array option }

type CorruptRecord = char array

type StockSymbolRecord =
    | Active of AnyStock
    | Inactive of AnyStock
    | Free of AnyStock option
    | Corrupt of CorruptRecord

type FactSheet =
    { HeaderRecord: HeaderRecord
      StockSymbolRecords: StockSymbolRecord list }

module Binary =
    let inline b (c: char) = int c &&& 0xFF
    let inline bu (c: char) = uint32 (int c &&& 0xFF)

    let inline anyCharRaw<'u> : Parser<char, 'u> =
        fun stream ->
            if stream.IsEndOfStream then
                Reply(Error, expectedString "any char")
            else
                Reply(stream.Read())

    let inline pint16le<'u> : Parser<int16, 'u> =
        pipe2 anyCharRaw anyCharRaw (fun c0 c1 -> int16 (b c0 ||| (b c1 <<< 8)))

    let inline puint16le<'u> : Parser<uint16, 'u> =
        pipe2 anyCharRaw anyCharRaw (fun c0 c1 -> uint16 (b c0 ||| (b c1 <<< 8)))

    let inline pint32le<'u> : Parser<int32, 'u> =
        pipe4 anyCharRaw anyCharRaw anyCharRaw anyCharRaw (fun c0 c1 c2 c3 ->
            (b c0) ||| (b c1 <<< 8) ||| (b c2 <<< 16) ||| (b c3 <<< 24))

    let inline puint32le<'u> : Parser<uint32, 'u> =
        pipe4 anyCharRaw anyCharRaw anyCharRaw anyCharRaw (fun c0 c1 c2 c3 ->
            (bu c0) ||| (bu c1 <<< 8) ||| (bu c2 <<< 16) ||| (bu c3 <<< 24))

    let private fourSpacesAsInt32 =
        let sp = int ' ' &&& 0xFF

        sp ||| (sp <<< 8) ||| (sp <<< 16) ||| (sp <<< 24)

    let private fourSpacesAsUInt32 = fourSpacesAsInt32 |> uint32

    let poptuint32le<'u> : Parser<uint32 option, 'u> =
        puint32le |>> (fun f -> if f = fourSpacesAsUInt32 then None else Some f)

    let private fourSpacesAsFloat32 =
        fourSpacesAsInt32 |> BitConverter.Int32BitsToSingle

    let inline pfloat32le<'u> : Parser<float32, 'u> =
        pint32le |>> BitConverter.Int32BitsToSingle

    let poptfloat32le<'u> : Parser<float32 option, 'u> =
        pfloat32le |>> (fun f -> if f = fourSpacesAsFloat32 then None else Some f)


module FactSheetParser =
    open Binary

    let pspace<'u> : Parser<char, 'u> = pchar '\x20'

    let pVersionNumber = pchar '\101' >>. skipChar '\000' >>% 101us

    let pHeaderRecord =
        pipe2 pVersionNumber puint16le (fun versionNumber recordLength ->
            { VersionNumber = versionNumber
              RecordLength = recordLength })
        >>= (fun x -> parray (int x.RecordLength - sizeof<HeaderRecord>) (pchar ' ') >>. preturn x)

    let pFreeFlag<'u> : Parser<FreeFlag, 'u> =
        choiceL
            [ pchar 'I' >>% FreeFlag.Inactive
              pchar 'A' >>% FreeFlag.Active
              pchar 'F' >>% FreeFlag.Free ]
            "FreeFlag"

    let pDateOnlyyyyMMdd<'u> : Parser<DateOnly option, 'u> =
        (parray 8 digit |>> fun d -> DateOnly.ParseExact(String(d), "yyyyMMdd") |> Some)
        <|> (parray 8 pspace >>% None)

    let pConversionFactor<'u> : Parser<ConversionFactor, 'u> =
        pipe3 pDateOnlyyyyMMdd (anyString 2) (anyString 2) (fun switchDate cvf preSwitchCvf ->
            { CVF = cvf
              SwitchDate = switchDate
              PreSwitchCVF = preSwitchCvf })

    let pSymbolMaster<'u> : Parser<SymbolMaster, 'u> =
        parse {
            let! oldSymbol = anyString 8
            let! name = anyString 40

            return!
                pipe5
                    (anyString 16)
                    (anyString 20)
                    (anyString 2)
                    (anyString 2)
                    (anyString 6)
                    (fun unused symbol sectorCode industryCode exchange ->
                        { OldSymbol = oldSymbol.Trim()
                          Name = name.Trim()
                          Unused = unused.Trim()
                          Symbol = symbol.Trim()
                          SectorCode = sectorCode
                          IndustryCode = industryCode
                          Exchange = exchange.Trim() })
        }

    let inline pQuarterly<'a, 'u> (p: Parser<'a, 'u>) : Parser<Quarterly<'a>, 'u> =
        pipe4 p p p p (fun oneQuarterAgo twoQuartersAgo threeQuartersAgo fourQuartersAgo ->
            { OneQuarterAgo = oneQuarterAgo
              TwoQuartersAgo = twoQuartersAgo
              ThreeQuartersAgo = threeQuartersAgo
              FourQuartersAgo = fourQuartersAgo })

    (* TODO: UserState *)
    let pStockOption optionCvf strikeDivide =
        pDateOnlyyyyMMdd
        |>> fun startDate ->
            match optionCvf, strikeDivide, startDate with
            | None, None, None -> None
            | _ ->
                { CVF = optionCvf
                  StrikeDivide = strikeDivide
                  StartDate = startDate }
                |> Some

    let pStudyFundamental<'u> : Parser<StudyFundamental, 'u> =
        pipe2 poptfloat32le poptfloat32le (fun tenDayBreakout bollingerBands ->
            { TenDayBreakout = tenDayBreakout
              BollingerBands = bollingerBands })

    let pFundamentalData
        earningsPerShare
        percentageOfSharesHeldByInstitutions
        stockBeta
        revenueGrowth5Year
        pe5YearAverage
        dividendGrowth5Year
        =
        parse {
            let! dividendYield = poptfloat32le
            let! latestAnnualTotalNetIncome = poptfloat32le
            let! latestAnnualOperatingRevenue = poptfloat32le
            let! incomeGrowth5Year = poptfloat32le
            let! priceEarningsRatio = poptfloat32le
            let! quarterlyFundamental = pQuarterly poptfloat32le |>> fun q -> { EarningsPerShare = q }
            let! earningsPerShareTotalLastYear = poptfloat32le
            let! epsGrowthFiveYear = poptfloat32le

            let basicFundamental =
                { EarningsPerShare = earningsPerShare
                  PercentageOfSharesHeldByInstitutions = percentageOfSharesHeldByInstitutions
                  StockBeta = stockBeta
                  DividendYield = dividendYield
                  PriceEarningsRatio = priceEarningsRatio }

            let annualFundamental =
                { OperatingRevenue = latestAnnualOperatingRevenue
                  NetIncome = latestAnnualTotalNetIncome
                  EarningsPerShare = earningsPerShareTotalLastYear }

            let fiveYearFundamental =
                { RevenueGrowth = revenueGrowth5Year
                  PEAverage = pe5YearAverage
                  DividendGrowth = dividendGrowth5Year
                  IncomeGrowth = incomeGrowth5Year
                  EarningsPerShare = epsGrowthFiveYear }

            let! study = pStudyFundamental

            return
                { Basic = basicFundamental
                  Quarterly = quarterlyFundamental
                  Annual = annualFundamental
                  FiveYear = fiveYearFundamental
                  Study = study }
        }

    (* TODO: UserState *)
    let pStockSymbolRecord (recordLength: uint16) (csiNum: uint32) =
        (* TODO: UserState *)
        let parseStockSymbolRecord =
            parse {
                let! symbolMaster = pspace >>. pSymbolMaster
                let! conversionFactor = pConversionFactor
                (* TODO: stopDate only read for inactive, and startDate will always be present for inactive *)
                let! startDate, stopDate = tuple2 pDateOnlyyyyMMdd pDateOnlyyyyMMdd

                let! optionCvf, optionStrikeDivide =
                    tuple2
                        (attempt (skipChar ' ' .>> skipChar ' ' >>% None) <|> (anyString 2 |>> Some))
                        (skipChar ' ' >>% None <|> (anyChar |>> Some))

                (* TODO: UserState *)
                let! hasStockFundamentalData =
                    choiceL [ pchar 'Y' >>% true; pchar 'N' >>% false; pchar ' ' >>% false ] "HasStockFundamentalData"

                let! currency = anyString 3 .>> skipArray 3 pspace

                let! earningsPerShare =
                    if hasStockFundamentalData then
                        poptfloat32le
                    else
                        skipArray 4 pspace >>% None

                let! outstandingShares, numberOfInstitutionalShareHolders = tuple2 poptuint32le poptuint32le

                let! stockOption, fundamentalData =
                    pipe5
                        poptfloat32le
                        poptfloat32le
                        poptfloat32le
                        poptfloat32le
                        poptfloat32le
                        (fun
                            percentageOfSharesHeldByInstitutions
                            stockBeta
                            revenueGrowth5Year
                            pe5YearAverage
                            dividendGrowth5Year ->
                            tuple2
                                (pStockOption optionCvf optionStrikeDivide)
                                (pFundamentalData
                                    earningsPerShare
                                    percentageOfSharesHeldByInstitutions
                                    stockBeta
                                    revenueGrowth5Year
                                    pe5YearAverage
                                    dividendGrowth5Year
                                 |>> Some))
                    >>= id

                (* TODO: Cleanup second attempt throughout file *)
                let reservedLength = int recordLength - sizeof<byte> - 225

                let! reserved =
                    (attempt (skipArray reservedLength pspace) >>% None)
                    <|> (parray reservedLength anyCharRaw |>> Some)

                return
                    { Stock =
                        { CsiNum = csiNum
                          SymbolMaster = symbolMaster
                          Currency = currency
                          ConversionFactor = conversionFactor
                          StockOption = stockOption
                          FundamentalData = fundamentalData
                          OutstandingShares = outstandingShares
                          NumberOfInstitutionalShareHolders = numberOfInstitutionalShareHolders }
                      StartDate = startDate
                      StopDate = stopDate
                      Reserved = reserved }
            }

        pFreeFlag
        >>= (fun freeFlag ->
            match freeFlag with
            | FreeFlag.Active -> parseStockSymbolRecord |>> (StockSymbolRecord.Active >> Some)
            | FreeFlag.Inactive -> parseStockSymbolRecord |>> (StockSymbolRecord.Inactive >> Some)
            | FreeFlag.Free ->
                (attempt (skipArray (int recordLength - sizeof<byte>) pspace) >>% None)
                (* TODO: fix this *)
                <|> (attempt parseStockSymbolRecord |>> (Some >> StockSymbolRecord.Free >> Some))
                <|> (attempt (parray (int recordLength - sizeof<byte>) anyCharRaw)
                     |>> (StockSymbolRecord.Corrupt >> Some)))

    let pStockSymbolRecordWithCsiNum (recordLength: uint16) : Parser<StockSymbolRecord option, uint32> =
        getUserState
        >>= fun csiNum -> pStockSymbolRecord recordLength csiNum .>> (updateUserState (fun s -> s + 1u))


    let pFactSheet =
        (pHeaderRecord
         >>= fun h ->
             (* TODO: The offset in the file, number of records plus 1000 is csi num *)
             many (pStockSymbolRecordWithCsiNum h.RecordLength) .>> eof
             |>> fun s ->
                 { HeaderRecord = h
                   StockSymbolRecords = s |> List.choose id })

    let parseFactSheet (path: string) =
        use stream = new FileStream(path, FileMode.Open, FileAccess.Read)
        let encoding = Encoding.GetEncoding("ISO-8859-1")
        runParserOnStream pFactSheet 1000u path stream encoding

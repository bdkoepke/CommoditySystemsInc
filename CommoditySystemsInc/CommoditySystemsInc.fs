namespace CommoditySystemsInc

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

type StockSymbolRecord =
    { FreeFlag: FreeFlag
      Reserved: char array }

type FactSheet =
    { HeaderRecord: HeaderRecord
      StockSymbolRecords: StockSymbolRecord list }

module Binary =
    let inline b (c: char) = int c &&& 0xFF

    let pint16le<'u> : Parser<int16, 'u> =
        pipe2 anyChar anyChar (fun c0 c1 -> int16 (b c0 ||| (b c1 <<< 8)))

    let puint16le<'u> : Parser<uint16, 'u> =
        pipe2 anyChar anyChar (fun c0 c1 -> uint16 (b c0 ||| (b c1 <<< 8)))

    let anyCharRaw: Parser<char, unit> =
        fun stream ->
            if stream.IsEndOfStream then
                Reply(Error, expectedString "any char")
            else
                Reply(stream.Read())


module FactSheetParser =
    open Binary

    let pspace<'u> : Parser<char, 'u> = pchar '\x20'

    let pVersionNumber = pchar '\101' >>. skipChar '\000' >>% 101us

    let pHeaderRecord =
        pipe2 pVersionNumber puint16le (fun versionNumber recordLength ->
            { VersionNumber = versionNumber
              RecordLength = recordLength })
        >>= (fun x -> parray (int x.RecordLength - sizeof<HeaderRecord>) (pchar ' ') >>. preturn x)

    let pFreeFlag =
        choiceL [ pchar 'I' >>% Inactive; pchar 'A' >>% Active; pchar 'F' >>% Free ] "FreeFlag"

    let pStockSymbolRecord (recordLength: uint16) =
        let parseStockSymbolRecord freeFlag =
            let n = (int recordLength - sizeof<byte>)

            parray n anyCharRaw
            |>> (fun reserved ->
                { Reserved = reserved
                  FreeFlag = freeFlag })

        pFreeFlag
        >>= (fun freeFlag ->
            match freeFlag with
            | Active
            | Inactive -> parseStockSymbolRecord freeFlag |>> Some
            | Free ->
                ((attempt (skipArray (int recordLength - sizeof<byte>) pspace) >>% None)
                 (* TODO: fix this *)
                 <|> (attempt (parseStockSymbolRecord freeFlag) |>> Some)))

    let pFactSheet =
        (pHeaderRecord
         >>= fun h ->
             many (pStockSymbolRecord h.RecordLength)
             |>> fun s ->
                 { HeaderRecord = h
                   StockSymbolRecords = (s |> List.choose id) })
        .>> eof

    let parseFactSheet (path: string) =
        use stream = new FileStream(path, FileMode.Open, FileAccess.Read)
        let encoding = Encoding.GetEncoding("ISO-8859-1")
        runParserOnStream pFactSheet () path stream encoding

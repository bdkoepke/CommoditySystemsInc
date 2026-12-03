/// http://ua2.csidata.com/custserv/onlinehelp/HowToGuide/UaOleApi.htm
module PortfolioFile

open System.IO
open System.Text
open Document
open FParsec
open Parsers
open Writers
open Portfolio

type Header =
    {
        FileVersion: int32
        PortfolioCount: int32
    }

    static member Parse: Parser<Header, 'u> =
        pipe2
            ((pentry pint32 "File Version")
             >>= (fun x -> if x = 211 then preturn x else fail "fileVersion"))
            (pentry pint32 "Portfolio Count")
            (fun fileVersion portfolioCount ->
                {
                    FileVersion = fileVersion
                    PortfolioCount = portfolioCount
                })

    member this.Write(sb: StringBuilder) =
        [
            Primitives.wentity "File Version" this.FileVersion
            Primitives.wentity "Portfolio Count" this.PortfolioCount
        ]
        |> List.fold (fun (sb: StringBuilder) -> sb.AppendLine) sb


type PortfolioFile =
    {
        Header: Header
        Portfolios: Portfolio list
        FileCount: int32
        Documents: PortfolioDocument list
    }

    static member Parse: Parser<PortfolioFile, 'u> =
        parse {
            let! header = Header.Parse
            let! portfolios = parray header.PortfolioCount Portfolio.Parse |>> Array.toList
            do! spaces >>. skipString "donewithportfolios"
            let! fileCount = pentry pint32 "File Count"
            let! documents = parray fileCount PortfolioDocument.Parse |>> Array.toList

            return
                {
                    Header = header
                    Portfolios = portfolios
                    FileCount = fileCount
                    Documents = documents
                }
        }

let parsePortfolioFile (path: string) u =
    let string = File.ReadAllText(path, Encoding.Latin1)
    runParserOnString PortfolioFile.Parse u path string

let writePortfolioFile (path: string) (portfolioFile: PortfolioFile) =
    StringBuilder()
    |> portfolioFile.Header.Write
    |> (fun sb -> portfolioFile.Portfolios |> List.fold (fun sb p -> p.Write sb) sb)
    |> (fun sb -> sb.AppendLine "donewithportfolios")
    |> _.AppendLine(Primitives.wentity "File Count" (portfolioFile.FileCount |> string))
    |> (fun sb -> portfolioFile.Documents |> List.fold (fun sb d -> d.Write sb) sb)
    |> (fun sb -> File.WriteAllText(path, sb.ToString(), Encoding.Latin1))

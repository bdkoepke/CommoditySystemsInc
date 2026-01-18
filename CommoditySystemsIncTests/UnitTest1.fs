module CommoditySystemsIncTests

open CommoditySystemsInc
open FParsec
open NUnit.Framework

[<SetUp>]
let Setup () = ()

[<Test>]
let Test1 () =
    let fs = FactSheetParser.parseFactSheet "/home/brandon/Downloads/sdbfact2.adm"

    match fs with
    | Failure(error, parserError, _) -> Assert.Fail()
    | Success(result, _, _) ->
        let free = result.StockSymbolRecords |> List.filter (fun x -> x.FreeFlag = Free)
        ()

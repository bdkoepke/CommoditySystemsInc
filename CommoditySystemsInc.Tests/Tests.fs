module Tests

open System.IO
open CommoditySystemsInc
open FParsec
open Xunit

[<Fact>]
let Test1 () =
    let fs =
        Path.Combine(__SOURCE_DIRECTORY__, "expected", "sdbfact2.adm")
        |> FactSheet.parseFactSheet

    match fs with
    | Failure(error, _, _) -> Assert.Fail(error)
    | Success _ -> ()

[<Fact>]
let TestPortfile () =
    let exampleFilePath = Path.Combine(__SOURCE_DIRECTORY__, "expected", "portfile.adm")
    let res = PortfolioFile.parsePortfolioFile exampleFilePath ()

    match res with
    | Failure(error, _, _) -> Assert.Fail(error)
    | Success(result, _, _) ->
        let actualFilePath = Path.Combine(__SOURCE_DIRECTORY__, "actual", "portfile.adm")
        PortfolioFile.writePortfolioFile actualFilePath result
        let expected = File.ReadAllText exampleFilePath
        let actual = File.ReadAllText actualFilePath

        Assert.Equal(expected, actual)

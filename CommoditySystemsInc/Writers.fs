module Writers

open System
open Microsoft.FSharp.Quotations
open Microsoft.FSharp.Quotations.Patterns

module Primitives =
    let inline wentity name value = $"{value} {name}"

    let inline wenum (e: 'T when 'T: enum<int>) = (int e).ToString()

    let inline wbool b = if b then "1" else "0"

    let inline wquoted s = "\"" + s + "\""

    let inline wlist (toEntityPart: 'a -> string) (items: 'a list) =
        items |> List.map toEntityPart |> String.concat "" |> wquoted

    let inline wdateOnlyOption (d: DateOnly option) =
        match d with
        | Some d when d = DateOnly.MaxValue -> "0"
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

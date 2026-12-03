module Parsers

open System
open FParsec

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

let pbool<'u> : Parser<bool, 'u> =
    pint32
    >>= (function
    | 0 -> preturn false
    | 1 -> preturn true
    | x -> fail $"Invalid bool {x}")

let anyQuotedString<'u> : Parser<string, 'u> =
    between (pchar '"') (pchar '"') (manyChars (satisfy ((<>) '"')))

let penumEntry<'T, 'u when 'T: enum<int>> label = pentry (penumL<'T, 'u> label) label

let plist<'u, 'v> (parse: Parser<'u, 'v>) =
    between (pchar '"') (pchar '"') (many (notFollowedBy (pchar '"') >>. parse))

let pdateOnlyOption<'u> : Parser<DateOnly option, 'u> =
    pint32
    |>> (fun x ->
        if x = -1 then
            None
        elif x = 0 then
            Some DateOnly.MaxValue
        else
            let year = x / 10000
            let month = (x % 10000) / 100
            let day = x % 100
            Some(DateOnly(year, month, day)))

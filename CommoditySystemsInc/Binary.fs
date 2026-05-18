namespace CommoditySystemsInc

open System
open FParsec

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

type ParserBuilder() =
    member inline _.Bind(p: Parser<'a, 'u>, f: 'a -> Parser<'b, 'u>) : Parser<'b, 'u> = p >>= f
    member inline _.Return(x: 'a) : Parser<'a, 'u> = preturn x
    member inline _.ReturnFrom(p: Parser<'a, 'u>) : Parser<'a, 'u> = p
    member inline _.Delay(f: unit -> Parser<'a, 'u>) : Parser<'a, 'u> = fun stream -> f () stream
    member inline _.Zero() : Parser<unit, 'u> = preturn ()

[<AutoOpen>]
module ParserBuilderModule =
    let parse = ParserBuilder()

namespace Hello.Parsing

open System.Text
open System.Collections.Generic


type InputByteStream(source: System.IO.Stream, onError: ParseError -> unit) =

    let pushbackStack = Stack<Rune>()
    let mutable lookaheadRune: Rune voption = ValueNone
    let reader = new System.IO.StreamReader(source, System.Text.Encoding.UTF8)

    let isNull (r: Rune) = r = Rune(0x0)

    let isAsciiWhitespace (r: Rune) =
        r = Rune(0x9)
        || r = Rune(0xA)
        || r = Rune(0xC)
        || r = Rune(0xD)
        || r = Rune(0x20)

    let isControl (r: Rune) =
        r <= Rune(0x1f) || (r >= Rune(0x7f) && r <= Rune(0x9f))

    let isNonCharacter (r: Rune) =
        r >= Rune(0xfdd0) && r <= Rune(0xFDEF)
        || r = Rune(0xfffe)
        || r = Rune(0xffff)
        || r = Rune(0x1fffe)
        || r = Rune(0x1ffff)
        || r = Rune(0x2fffe)
        || r = Rune(0x2ffff)
        || r = Rune(0x3fffe)
        || r = Rune(0x3ffff)
        || r = Rune(0x4fffe)
        || r = Rune(0x4ffff)
        || r = Rune(0x5fffe)
        || r = Rune(0x5ffff)
        || r = Rune(0x6fffe)
        || r = Rune(0x6ffff)
        || r = Rune(0x7fffe)
        || r = Rune(0x7ffff)
        || r = Rune(0x8fffe)
        || r = Rune(0x8ffff)
        || r = Rune(0x9fffe)
        || r = Rune(0x9ffff)
        || r = Rune(0xafffe)
        || r = Rune(0xaffff)
        || r = Rune(0xbfffe)
        || r = Rune(0xbffff)
        || r = Rune(0xcfffe)
        || r = Rune(0xcffff)
        || r = Rune(0xdfffe)
        || r = Rune(0xdffff)
        || r = Rune(0xefffe)
        || r = Rune(0xeffff)
        || r = Rune(0xffffe)
        || r = Rune(0xfffff)
        || r = Rune(0x10fffe)
        || r = Rune(0x10ffff)

    let finishSurrogate (high) : Rune voption =
        match reader.Read() with
        | low when System.Char.IsLowSurrogate(char low) -> ValueSome(Rune(char high, char low))
        | _ -> ValueSome(Rune.ReplacementChar)

    let decodeNext () : Rune voption =
        match reader.Read() with
        | -1 -> ValueNone
        | high when System.Char.IsHighSurrogate(char high) -> finishSurrogate high
        | c -> ValueSome(Rune(char c))

    let readRaw () : Rune voption =
        match lookaheadRune with
        | ValueSome rune -> 
            lookaheadRune <- ValueNone
            ValueSome rune
        | ValueNone -> decodeNext ()

    let readNewline () : Rune voption =
        match readRaw () with
        | ValueSome next when next <> Rune '\n' -> lookaheadRune <- ValueSome next
        | _ -> ()

        ValueSome(Rune '\n')

    let checkRune r =
        if isNonCharacter r then
            onError ParseError.NonCharacterInInputStream
        elif isControl r && not (isAsciiWhitespace r) && not (isNull r) then
            onError ParseError.ControlCharacterInInputStream

    member this.Next() : Rune voption =
        if (pushbackStack.Count > 0) then
            ValueSome(pushbackStack.Pop())
        else
            match readRaw () with
            | ValueNone -> ValueNone
            | ValueSome r when r = Rune '\r' -> readNewline ()
            | ValueSome r ->
                checkRune r
                ValueSome r

    member this.PushBack(rune: Rune) : unit = pushbackStack.Push rune

    interface System.IDisposable with
        member this.Dispose() = reader.Dispose()

namespace Hello.Parsing

open System.Text
open System.Collections.Generic
open Hello.Parsing.Codepoint
open System

type InputItem =
    | Codepoint of Rune
    | EOF

type InputStream(source: System.IO.Stream, onError: ParseError -> unit) =

    let pushbackStack = Stack<Rune>()
    let mutable lookaheadRune: Rune voption = ValueNone
    let reader = new System.IO.StreamReader(source, System.Text.Encoding.UTF8)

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
        if Codepoint.IsNonCharacter r then
            onError ParseError.NonCharacterInInputStream
        elif
            Codepoint.IsControl r
            && not (Codepoint.IsAsciiWhitespace r)
            && not (Codepoint.IsNull r)
        then
            onError ParseError.ControlCharacterInInputStream

    let next () : Rune voption =
        if pushbackStack.Count > 0 then
            ValueSome(pushbackStack.Pop())
        else
            match readRaw () with
            | ValueNone -> ValueNone
            | ValueSome r when r = Rune '\r' -> readNewline ()
            | ValueSome r ->
                checkRune r
                ValueSome r

    member this.Next() : InputItem =
        match next () with
        | ValueSome r -> Codepoint r
        | ValueNone -> EOF

    member this.Peek() : InputItem =
        match next () with
        | ValueSome r ->
            pushbackStack.Push r
            Codepoint r
        | ValueNone -> EOF

    member this.PushBack(rune: Rune) : unit = pushbackStack.Push rune

    member this.Match(pattern: string, isCaseSensitve: bool) =
        let patternRunes = pattern.EnumerateRunes() |> List.ofSeq
        let consumed = ResizeArray<Rune>()

        let rec loop i =
            if i >= pattern.Length then
                true
            else
                let c = next ()

                match c with
                | ValueNone ->
                    for k = consumed.Count - 1 downto 0 do
                        pushbackStack.Push consumed[k]

                    false
                | ValueSome r ->
                    consumed.Add r

                    if
                        patternRunes[i]
                            .Equals(
                                r,
                                if isCaseSensitve then
                                    StringComparison.Ordinal
                                else
                                    StringComparison.OrdinalIgnoreCase
                            )
                    then
                        loop (i + 1)
                    else
                        for k = consumed.Count - 1 downto 0 do
                            pushbackStack.Push consumed[k]

                        false

        loop 0


    interface System.IDisposable with
        member this.Dispose() = reader.Dispose()

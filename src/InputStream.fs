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
    let mutable lookaheadRune: Rune option = None
    let reader = new System.IO.StreamReader(source, System.Text.Encoding.UTF8)

    let readRaw () : Rune option =
        match lookaheadRune with
        | Some rune ->
            lookaheadRune <- None
            Some rune
        | None ->
            match reader.Read() with
            | -1 -> None
            | high when System.Char.IsHighSurrogate(char high) ->
                match reader.Read() with
                | low when System.Char.IsLowSurrogate(char low) -> Some(Rune(char high, char low))
                | _ -> Some(Rune.ReplacementChar)

            | c -> Some(Rune(char c))


    let checkRune r =
        if IsNonCharacter r then
            onError NonCharacterInInputStream
        elif
            IsControl r
            && not (IsAsciiWhitespace r)
            && not (IsNull r)
        then
            onError ControlCharacterInInputStream

    let next () : Rune option =
        if pushbackStack.Count > 0 then
            Some(pushbackStack.Pop())
        else
            match readRaw () with
            | None -> None
            | Some r when r = Rune '\r' ->
                match readRaw () with
                | Some next when next <> Rune '\n' -> lookaheadRune <- Some next
                | _ -> ()

                Some(Rune '\n')
            | Some r ->
                checkRune r
                Some r

    member this.Next() : InputItem =
        match next () with
        | Some r -> Codepoint r
        | None -> EOF

    member this.Peek() : InputItem =
        match next () with
        | Some r ->
            pushbackStack.Push r
            Codepoint r
        | None -> EOF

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
                | None ->
                    for k = consumed.Count - 1 downto 0 do
                        pushbackStack.Push consumed[k]

                    false
                | Some r ->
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

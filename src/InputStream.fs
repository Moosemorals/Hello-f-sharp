namespace Hello.Parsing

open System.Text
open System.Collections.Generic
open Hello.Parsing.Unicode
open System

[<Struct>]
type private PushbackRune = { Rune: Rune; Checked: bool }

type InputStream(source: System.IO.Stream, onError: ParseError -> unit) =

    let pushbackStack = Stack<PushbackRune>()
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
        elif IsControl r && not (IsAsciiWhitespace r) && not (IsNull r) then
            onError ControlCharacterInInputStream

    let readEntry () : PushbackRune option =
        if pushbackStack.Count > 0 then
            Some(pushbackStack.Pop())
        else
            match readRaw () with
            | None -> None
            | Some r when r = Rune '\r' ->
                match readRaw () with
                | Some next when next <> Rune '\n' -> lookaheadRune <- Some next
                | _ -> ()

                Some { Rune = Rune '\n'; Checked = true }
            | Some r -> Some { Rune = r; Checked = false }

    let commit e =
        if not e.Checked then checkRune e.Rune
        e.Rune

    member this.Next() =
        match readEntry() with
        | Some e -> Some(commit e)
        | None -> None

    member this.Peek() =
        match readEntry() with
        | Some r ->
            pushbackStack.Push r
            Some r.Rune
        | None -> None

    member this.PushBack(rune: Rune) : unit = pushbackStack.Push {Rune =rune; Checked = true }

    member this.Match(pattern: string, isCaseSensitve: bool) =
        let patternRunes = pattern.EnumerateRunes() |> List.ofSeq
        let consumed = ResizeArray<PushbackRune>()

        let rec loop i =
            if i >= pattern.Length then
                // Found a match
                for e in consumed do
                    commit e |> ignore
                true
            else
                let c = readEntry()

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
                                r.Rune,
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

module Html5libTokenizerTests

open System
open System.Collections.Concurrent
open System.IO
open System.Text
open System.Text.Json
open NUnit.Framework
open Hello.Parsing

type Tok =
    | Doc of name: string option * publicId: string option * systemId: string option * correctness: bool
    | Start of name: string * attributes: (string * string) list * selfClosing: bool
    | End of name: string
    | Cmt of string
    | PI of string * string
    | Chars of string

let private testsDir =
    Path.Combine(AppContext.BaseDirectory, "html5lib-tests", "tokenizer")

// namedEntities.test is large; parse each file once rather than once per case.
let private files = ConcurrentDictionary<string, JsonElement[]>()

let private loadTests (file: string) =
    files.GetOrAdd(
        file,
        fun f ->
            use doc = JsonDocument.Parse(File.ReadAllText(Path.Combine(testsDir, f)))

            match doc.RootElement.TryGetProperty "tests" with
            | true, tests -> tests.EnumerateArray() |> Seq.map _.Clone() |> Array.ofSeq
            // xmlViolation.test uses "xmlViolationTests" and assumes infoset coercion, which we don't do.
            | _ -> [||]
    )

let private optionalString (e: JsonElement) =
    if e.ValueKind = JsonValueKind.Null then
        None
    else
        Some(e.GetString())

let private initialStates (t: JsonElement) =
    match t.TryGetProperty "initialStates" with
    | true, s -> [ for x in s.EnumerateArray() -> x.GetString() ]
    | _ -> [ "Data state" ]

let private isDoubleEscaped (t: JsonElement) =
    match t.TryGetProperty "doubleEscaped" with
    | true, v -> v.GetBoolean()
    | _ -> false

// Cases whose state has no entry here are reported as ignored, so add states as they're implemented.
let private tokenizerState (name: string) : (Tokenizer -> unit -> Step) option =
    match name with
    | "Data state" -> Some(fun t -> t.DataState)
    | "RCDATA state" -> Some(fun t -> t.RCDataState)
    | _ -> None

let private hasLastStartTag (t: JsonElement) =
    fst (t.TryGetProperty "lastStartTag")

// doubleEscaped inputs carry lone surrogates that neither UTF-8 nor Rune can represent, and the
// tokenizer has no way to seed the last start tag needed for "appropriate end tag" checks.
let private isSupported (t: JsonElement) (state: string) =
    (tokenizerState state).IsSome && not (isDoubleEscaped t) && not (hasLastStartTag t)

// Most '.' and '+' in descriptions are a trailing full stop or "U+XXXX" notation; rewriting those
// readably leaves TestNames.displayArg to escape only the few that are part of the HTML being tested.
let private describe (description: string) =
    let codePoint (m: RegularExpressions.Match) =
        let hex = m.Groups[1].Value.ToUpperInvariant()

        if hex.Length <= 4 then
            "\\u" + hex.PadLeft(4, '0')
        else
            "\\U" + hex.PadLeft(8, '0')

    let withoutStop =
        if description.EndsWith '.' then
            description[.. description.Length - 2]
        else
            description

    RegularExpressions.Regex.Replace(withoutStop, @"U\+([0-9A-Fa-f]{4,6})", codePoint)

let private cases (supported: bool) : seq<TestCaseData> =
    seq {
        if not (Directory.Exists testsDir) then
            failwith $"html5lib fixtures not found at {testsDir}; run 'git submodule update --init'."

        for path in Directory.GetFiles(testsDir, "*.test") |> Array.sort do
            let file = Path.GetFileName path

            for index, t in Array.indexed (loadTests file) do
                for state in initialStates t do
                    if isSupported t state = supported then
                        let description = t.GetProperty("description").GetString() |> describe

                        let stateLabel =
                            if state = "Data state" then
                                ""
                            else
                                state.Replace(" state", "") + ": "

                        // The '.' makes Ionide nest cases under their fixture file; indexes are padded so
                        // the alphabetical tree order matches file order.
                        let name =
                            $"{Path.GetFileNameWithoutExtension file}.{index:D4} {stateLabel}{TestNames.displayArg description}"

                        yield TestCaseData(file, index, state).SetName(name)
    }

let supportedCases () = cases true
let unsupportedCases () = cases false

let private coalesce (tokens: Tok seq) =
    let out = ResizeArray<Tok>()
    let pending = StringBuilder()

    let flush () =
        if pending.Length > 0 then
            out.Add(Chars(pending.ToString()))
            pending.Clear() |> ignore

    for t in tokens do
        match t with
        | Chars s -> pending.Append s |> ignore
        | other ->
            flush ()
            out.Add other

    flush ()
    List.ofSeq out

let private parseExpectedToken (e: JsonElement) =
    let a = e.EnumerateArray() |> Array.ofSeq

    match a[0].GetString() with
    | "DOCTYPE" -> Doc(optionalString a[1], optionalString a[2], optionalString a[3], a[4].GetBoolean())
    | "StartTag" ->
        let attributes =
            [ for p in a[2].EnumerateObject() -> p.Name, p.Value.GetString() ] |> List.sort

        Start(a[1].GetString(), attributes, a.Length > 3 && a[3].GetBoolean())
    | "EndTag" -> End(a[1].GetString())
    | "Comment" -> Cmt(a[1].GetString())
    | "ProcessingInstruction" -> PI(a[1].GetString(), a[2].GetString())
    | "Character" -> Chars(a[1].GetString())
    | other -> failwith $"Unknown html5lib token type '{other}'"

let private toTok (token: Token) =
    match token with
    | Doctype(name, publicId, systemId, forceQuirks) -> Some(Doc(name, publicId, systemId, not forceQuirks))
    | StartTag(name, attributes, selfClosing) ->
        Some(Start(name.ToString(), attributes |> List.map (fun a -> a.Name, a.Value) |> List.sort, selfClosing))
    | EndTag(name, _) -> Some(End(name.ToString()))
    | Comment data -> Some(Cmt data)
    | Character r -> Some(Chars(r.ToString()))
    | ProcessingInstruction(target, data) -> Some(PI(target, data))
    | EndOfFile -> None

// html5lib uses the spec's kebab-case error codes; ParseError cases are their PascalCase forms.
let private errorCode (e: ParseError) =
    let name = string e
    let sb = StringBuilder()

    name
    |> String.iteri (fun i c ->
        if i > 0 && Char.IsUpper c then
            sb.Append('-') |> ignore

        sb.Append(Char.ToLowerInvariant c) |> ignore)

    sb.ToString()

let private run (file: string) (index: int) (initialState: string) =
    let t = (loadTests file)[index]

    let expectedTokens =
        t.GetProperty("output").EnumerateArray()
        |> Seq.map parseExpectedToken
        |> coalesce

    let expectedErrors =
        match t.TryGetProperty "errors" with
        | true, errs -> [ for e in errs.EnumerateArray() -> e.GetProperty("code").GetString() ]
        | _ -> []

    let errors = ResizeArray<ParseError>()
    let tokens = ResizeArray<Token>()
    let bytes = Encoding.UTF8.GetBytes(t.GetProperty("input").GetString())
    use input = new InputStream(new MemoryStream(bytes), errors.Add)

    let tokenizer =
        Tokenizer(
            input,
            errors.Add,
            (fun e ->
                (tokens.Add e
                 None))
        )

    match tokenizerState initialState with
    | Some state -> tokenizer.Run(state tokenizer)
    | None -> Assert.Ignore $"Initial state '{initialState}' is not implemented"

    // Word boundaries in spec codes don't always match PascalCase splits (e.g. "noncharacter" vs
    // NonCharacter), so match ignoring hyphens, then display the spec's spelling when it matches.
    let normalise (code: string) =
        code.Replace("-", "").ToLowerInvariant()

    let toSpecCode (e: ParseError) =
        let code = errorCode e

        expectedErrors
        |> List.tryFind (fun x -> normalise x = normalise code)
        |> Option.defaultValue code

    // Arrays rather than F# lists: NUnit compares lists via IStructuralEquatable and omits the element diff.
    Assert.That(tokens |> Seq.choose toTok |> coalesce |> Array.ofList, Is.EqualTo<Tok>(Array.ofList expectedTokens))
    // Locations aren't compared because ParseError doesn't carry line/col yet.
    Assert.That(errors |> Seq.map toSpecCode |> Array.ofSeq, Is.EqualTo<string>(Array.ofList expectedErrors))

[<TestCaseSource(nameof supportedCases)>]
[<Category("html5lib")>]
let ``html5lib tokenizer`` (file: string, index: int, initialState: string) = run file index initialState

[<TestCaseSource(nameof unsupportedCases)>]
[<Category("html5lib")>]
[<Ignore("Needs an unimplemented initial state, lastStartTag, or lone-surrogate (doubleEscaped) support")>]
let ``html5lib tokenizer (unsupported)`` (file: string, index: int, initialState: string) =
    run file index initialState

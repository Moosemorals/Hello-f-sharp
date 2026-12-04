module TokenizerTests

open System.IO
open System.Text
open NUnit.Framework
open Hello.Parsing

[<Test>]
let ``Data emits NUL then EOF and reports an unexpected null`` () =
    let errors = ResizeArray<ParseError>()
    let tokens = ResizeArray<Token>()
    use input = new InputStream(new MemoryStream [| 0uy |], errors.Add)

    let tokenizer =
        Tokenizer(
            input,
            errors.Add,
            (fun e ->
                (tokens.Add e
                 None))
        )

    tokenizer.Run()

    Assert.That(Array.ofSeq tokens, Is.EqualTo<Token>([| Token.Character(Rune 0); Token.EndOfFile |]))
    Assert.That(Array.ofSeq errors, Is.EqualTo<ParseError>([| ParseError.UnexpectedNullCharacter |]))


let tagCases: TestCaseData list =
    let cases = ResizeArray<TestCaseData>()

    let add (raw: string, tokens: Token list, errors: ParseError list) =
        cases.Add(TestCaseData(raw, tokens, errors).SetArgDisplayNames(TestNames.displayArg raw))

    do
        add("<", [ Token.Character(Rune '<'); Token.EndOfFile ], [ ParseError.EofBeforeTagName ])

        add(
            "<7",
            [ Token.Character(Rune '<'); Token.Character(Rune '7'); Token.EndOfFile ],
            [ ParseError.InvalidFirstCharacterOfTagName ]
        )

        add("<a>", [ Token.StartTag("a", [], false); Token.EndOfFile ], [])

        add(
            "<a>b</a>",
            [
                Token.StartTag("a", [], false)
                Token.Character(Rune 'b')
                Token.EndTag("a", [])
                Token.EndOfFile
            ],
            []
        )

        add("<a/>", [ Token.StartTag("a", [], true); Token.EndOfFile ], [])
        add("<a b>", [ Token.StartTag("a", [ { Name = "b"; Value = "" } ], false); Token.EndOfFile ], [])
        add("<a b=c>", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])

        add(
            "<a b=c\u0000d>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "c\uFFFDd" } ], false)
                Token.EndOfFile
            ],
            [ ParseError.UnexpectedNullCharacter ]
        )

        // didn't know this - attribute names don't convert character refs
        add(
            "<a &quot;=c>",
            [
                Token.StartTag("a", [ { Name = "&quot;"; Value = "c" } ], false)
                Token.EndOfFile
            ],
            []
        )

        // fold case check
        add("<a B=c>", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])

        add("<a b='c'>", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])
        add("<a b=\"c\">", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])

        add(
            "<a =c>",
            [ Token.StartTag("a", [ { Name = "=c"; Value = "" } ], false); Token.EndOfFile ],
            [ ParseError.UnexpectedEqualsSignBeforeAttributeName ]
        )

        add(
            "<a/b>",
            [ Token.StartTag("a", [ { Name = "b"; Value = "" } ], false); Token.EndOfFile ],
            [ ParseError.UnexpectedSolidusInTag ]
        )

        add("</a>", [ Token.EndTag("a", []); Token.EndOfFile ], [])

        add(
            "</a b>",
            [ Token.EndTag("a", [ { Name = "b"; Value = "" } ]); Token.EndOfFile ],
            [ ParseError.EndTagWithAttributes ]
        )

        add(
            "</a b=c>",
            [ Token.EndTag("a", [ { Name = "b"; Value = "c" } ]); Token.EndOfFile ],
            [ ParseError.EndTagWithAttributes ]
        )

        add(
            "<a b=c b=d>",
            [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ],
            [ DuplicateAttribute ]
        )

        add(
            "<a b=c d=e>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "c" }; { Name = "d"; Value = "e" } ], false)
                Token.EndOfFile
            ],
            []
        )

        // Character reference tests
        add("&#65;", [ Token.Character(Rune 'A'); Token.EndOfFile ], [])
        add("&#x41;", [ Token.Character(Rune 0x41); Token.EndOfFile ], [])
        add("&#x4a;", [ Token.Character(Rune 0x4a); Token.EndOfFile ], [])
        add("&#x4A;", [ Token.Character(Rune 0x4a); Token.EndOfFile ], [])
        add("&quot;", [ Token.Character(Rune '"'); Token.EndOfFile ], [])
        add("&quot", [ Token.Character(Rune '"'); Token.EndOfFile ], [ MissingSemicolonAfterCharacterReference ])
        add("&QUOT", [ Token.Character(Rune '"'); Token.EndOfFile ], [ MissingSemicolonAfterCharacterReference ])

        add(
            "<a b=&quot;>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "\"" } ], false)
                Token.EndOfFile
            ],
            []
        )

        add(
            "<a b=&quo>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "&quo" } ], false)
                Token.EndOfFile
            ],
            []
        )


        add(
            "&QUOTX",
            [ Character(Rune '"'); Character(Rune 'X'); EndOfFile ],
            [ MissingSemicolonAfterCharacterReference ]
        )

        add("&Q", [ Token.Character(Rune '&'); Token.Character(Rune 'Q'); Token.EndOfFile ], [])

        add(
            "&Q;",
            [
                Token.Character(Rune '&')
                Token.Character(Rune 'Q')
                Token.Character(Rune ';')
                Token.EndOfFile
            ],
            [ UnknownNamedCharacterReference ]
        )

    List.ofSeq cases

[<TestCaseSource(nameof tagCases)>]
let ``open a tag with attributes doesn't catch fire``
    (raw: string, expectedTokens: Token list, expectedErrors: ParseError list)
    =

    let errors = ResizeArray<ParseError>()
    let tokens = ResizeArray<Token>()

    use input =
        new InputStream(new MemoryStream(Encoding.UTF8.GetBytes raw), errors.Add)

    let tokenizer =
        Tokenizer(
            input,
            errors.Add,
            (fun e ->
                tokens.Add e
                None)
        )

    tokenizer.Run()

    Assert.That(Array.ofSeq tokens, Is.EqualTo<Token>(Array.ofList expectedTokens))
    Assert.That(Array.ofSeq errors, Is.EqualTo<ParseError>(Array.ofList expectedErrors))

(*
{"description":"<!DOCTYPEa \\u001F",
"input":"<!DOCTYPEa \u001F",
"output":[["DOCTYPE", "a", null, null, false]],
"errors":[
    { "code": "missing-whitespace-before-doctype-name", "line": 1, "col": 10 },
    { "code": "control-character-in-input-stream", "line": 1, "col": 12 },
    { "code": "invalid-character-sequence-after-doctype-name", "line": 1, "col": 12 }
]},

*)

let stringToTokens (s: string) = s.EnumerateRunes() |> Seq.map Character

[<Test>]
let ``A specific test that's been isolated`` () =
    let raw = "<!DOCTYPEa \u001F"

    let expectedTokens = [ Doctype(Some "a", None, None, true); Token.EndOfFile ]

    let expectedErrors: ParseError list =
        [
            MissingWhitespaceBeforeDoctypeName
            ControlCharacterInInputStream
            InvalidCharacterSequenceAfterDoctypeName
        ]

    let errors = ResizeArray<ParseError>()
    let tokens = ResizeArray<Token>()

    use input =
        new InputStream(new MemoryStream(Encoding.UTF8.GetBytes raw), errors.Add)

    let tokenizer =
        Tokenizer(
            input,
            errors.Add,
            (fun e ->
                (tokens.Add e
                 None))
        )

    tokenizer.Run()

    Assert.That(Array.ofSeq tokens, Is.EqualTo<Token>(Array.ofList expectedTokens))
    Assert.That(Array.ofSeq errors, Is.EqualTo<ParseError>(Array.ofList expectedErrors))

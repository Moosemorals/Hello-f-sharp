module TokenizerTests

open System.IO
open System.Text
open Xunit
open Hello.Parsing

[<Fact>]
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

    Assert.Equal<Token>([ Token.Character(Rune 0); Token.EndOfFile ], tokens)
    Assert.Equal<ParseError>([ ParseError.UnexpectedNullCharacter ], errors)


type TagData() =
    inherit TheoryData<string, Token list, ParseError list>()

    do
        base.Add("<", [ Token.Character(Rune '<'); Token.EndOfFile ], [ ParseError.EofBeforeTagName ])

        base.Add(
            "<7",
            [ Token.Character(Rune '<'); Token.Character(Rune '7'); Token.EndOfFile ],
            [ ParseError.InvalidFirstCharacterOfTagName ]
        )

        base.Add("<a>", [ Token.StartTag("a", [], false); Token.EndOfFile ], [])

        base.Add(
            "<a>b</a>",
            [
                Token.StartTag("a", [], false)
                Token.Character(Rune 'b')
                Token.EndTag("a", [])
                Token.EndOfFile
            ],
            []
        )

        base.Add("<a/>", [ Token.StartTag("a", [], true); Token.EndOfFile ], [])
        base.Add("<a b>", [ Token.StartTag("a", [ { Name = "b"; Value = "" } ], false); Token.EndOfFile ], [])
        base.Add("<a b=c>", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])

        base.Add(
            "<a b=c\u0000d>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "c\uFFFDd" } ], false)
                Token.EndOfFile
            ],
            [ ParseError.UnexpectedNullCharacter ]
        )

        // didn't know this - attribute names don't convert character refs
        base.Add(
            "<a &quot;=c>",
            [
                Token.StartTag("a", [ { Name = "&quot;"; Value = "c" } ], false)
                Token.EndOfFile
            ],
            []
        )

        // fold case check
        base.Add("<a B=c>", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])

        base.Add("<a b='c'>", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])
        base.Add("<a b=\"c\">", [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ], [])

        base.Add(
            "<a =c>",
            [ Token.StartTag("a", [ { Name = "=c"; Value = "" } ], false); Token.EndOfFile ],
            [ ParseError.UnexpectedEqualsSignBeforeAttributeName ]
        )

        base.Add(
            "<a/b>",
            [ Token.StartTag("a", [ { Name = "b"; Value = "" } ], false); Token.EndOfFile ],
            [ ParseError.UnexpectedSolidusInTag ]
        )

        base.Add("</a>", [ Token.EndTag("a", []); Token.EndOfFile ], [])

        base.Add(
            "</a b>",
            [ Token.EndTag("a", [ { Name = "b"; Value = "" } ]); Token.EndOfFile ],
            [ ParseError.EndTagWithAttributes ]
        )

        base.Add(
            "</a b=c>",
            [ Token.EndTag("a", [ { Name = "b"; Value = "c" } ]); Token.EndOfFile ],
            [ ParseError.EndTagWithAttributes ]
        )

        base.Add(
            "<a b=c b=d>",
            [ Token.StartTag("a", [ { Name = "b"; Value = "c" } ], false); Token.EndOfFile ],
            [ DuplicateAttribute ]
        )

        base.Add(
            "<a b=c d=e>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "c" }; { Name = "d"; Value = "e" } ], false)
                Token.EndOfFile
            ],
            []
        )

        // Character reference tests
        base.Add("&#65;", [ Token.Character(Rune 'A'); Token.EndOfFile ], [])
        base.Add("&#x41;", [ Token.Character(Rune 0x41); Token.EndOfFile ], [])
        base.Add("&#x4a;", [ Token.Character(Rune 0x4a); Token.EndOfFile ], [])
        base.Add("&#x4A;", [ Token.Character(Rune 0x4a); Token.EndOfFile ], [])
        base.Add("&quot;", [ Token.Character(Rune '"'); Token.EndOfFile ], [])
        base.Add("&quot", [ Token.Character(Rune '"'); Token.EndOfFile ], [ MissingSemicolonAfterCharacterReference ])
        base.Add("&QUOT", [ Token.Character(Rune '"'); Token.EndOfFile ], [ MissingSemicolonAfterCharacterReference ])

        base.Add(
            "<a b=&quot;>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "\"" } ], false)
                Token.EndOfFile
            ],
            []
        )

        base.Add(
            "<a b=&quo>",
            [
                Token.StartTag("a", [ { Name = "b"; Value = "&quo" } ], false)
                Token.EndOfFile
            ],
            []
        )


        base.Add(
            "&QUOTX",
            [ Character(Rune '"'); Character(Rune 'X'); EndOfFile ],
            [ MissingSemicolonAfterCharacterReference ]
        )

        base.Add("&Q", [ Token.Character(Rune '&'); Token.Character(Rune 'Q'); Token.EndOfFile ], [])

        base.Add(
            "&Q;",
            [
                Token.Character(Rune '&')
                Token.Character(Rune 'Q')
                Token.Character(Rune ';')
                Token.EndOfFile
            ],
            [ UnknownNamedCharacterReference ]
        )

[<Theory>]
[<ClassData(typeof<TagData>)>]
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
                (tokens.Add e
                 None))
        )

    tokenizer.Run()

    Assert.Equal<Token>(expectedTokens, tokens |> List.ofSeq)
    Assert.Equal<ParseError>(expectedErrors, errors |> List.ofSeq)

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

[<Fact>]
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

    Assert.Equal<Token>(expectedTokens, tokens |> List.ofSeq)
    Assert.Equal<ParseError>(expectedErrors, errors |> List.ofSeq)

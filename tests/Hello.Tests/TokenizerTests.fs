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
    let tokenizer = Tokenizer(input, errors.Add, tokens.Add)

    tokenizer.Run()

    Assert.Equal<Token>([ Token.Character(Rune 0); Token.EndOfFile ], tokens)
    Assert.Equal<ParseError>([ ParseError.UnexpectedNullCharacter ], errors)


type TokenizerTheoryData() =
    inherit TheoryData<string, Token[], ParseError[]>()

    do
        base.Add("<a>", [| Token.StartTag("a", [], false); Token.EndOfFile |], [| |])
        base.Add("<a b>", [| Token.StartTag("a", [ { Name ="b"; Value = "" } ], false); Token.EndOfFile |], [| |])



[<Theory>]
[<ClassData(typeof<TokenizerTheoryData>)>]
let ``open a tag with attributes doesn't catch fire`` (raw: string, expectedTokens: Token[], expectedErrors: ParseError[]) =


    let errors = ResizeArray<ParseError>()
    let tokens = ResizeArray<Token>()

    use input = new InputStream(new MemoryStream(Encoding.UTF8.GetBytes raw), errors.Add)
    let tokenizer = Tokenizer(input, errors.Add, tokens.Add)

    tokenizer.Run()

    Assert.Equal<Token>(expectedTokens, tokens)
    Assert.Equal<ParseError>(expectedErrors, errors)

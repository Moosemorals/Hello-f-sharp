module TokenizerTests

open System.IO
open System.Text
open Xunit
open Hello.Parsing

[<Fact>]
let ``Data emits NUL then EOF and reports an unexpected null`` () =
    let errors = ResizeArray<ParseError>()
    let tokens = ResizeArray<Token>()
    use input = new InputByteStream(new MemoryStream([| 0uy |]), errors.Add)
    let tokenizer = Tokenizer(input, errors.Add, tokens.Add)

    tokenizer.Run()

    Assert.Equal<Token>([ Token.Character(Rune 0); Token.EndOfFile ], tokens)
    Assert.Equal<ParseError>([ ParseError.UnexpectedNullCharacter ], errors)

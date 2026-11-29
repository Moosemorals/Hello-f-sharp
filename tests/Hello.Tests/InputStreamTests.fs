module InputStreamTests

open System.IO
open System.Text
open Xunit
open Hello.Parsing

let private streamOf (s: string) =
    new InputStream(new MemoryStream(Encoding.UTF8.GetBytes s), ignore)

[<Fact>]
let ``Next returns code points in order then EOF`` () =
    use input = streamOf "ab"

    Assert.Equal(Codepoint(Rune 'a'), input.Next())
    Assert.Equal(Codepoint(Rune 'b'), input.Next())
    Assert.Equal(EOF, input.Next())

[<Fact>]
let ``PushBack returns pushed runes before the stream, last in first out`` () =
    use input = streamOf "c"
    input.PushBack(Rune 'a')
    input.PushBack(Rune 'b')

    Assert.Equal(Codepoint(Rune 'b'), input.Next())
    Assert.Equal(Codepoint(Rune 'a'), input.Next())
    Assert.Equal(Codepoint(Rune 'c'), input.Next())

let private readAll (input: InputStream) =
    let rec loop (acc: StringBuilder) =
        match input.Next() with
        | Codepoint rune -> loop (acc.Append(rune.ToString()))
        | EOF -> acc.ToString()

    loop (StringBuilder())

[<Theory>]
[<InlineData("a\nb", "a\nb")>]
[<InlineData("a\rb", "a\nb")>]
[<InlineData("a\r\nb", "a\nb")>]
[<InlineData("\r", "\n")>]
[<InlineData("\r\n", "\n")>]
[<InlineData("\n\r", "\n\n")>]
[<InlineData("\n\n", "\n\n")>]
[<InlineData("\r\r", "\n\n")>]
[<InlineData("\r\r\n", "\n\n")>]
[<InlineData("\r\n\r", "\n\n")>]
[<InlineData("\r\n\n", "\n\n")>]
[<InlineData("\n\r\n", "\n\n")>]
[<InlineData("\r\n\r\n", "\n\n")>]
[<InlineData("\r\r\r", "\n\n\n")>]
[<InlineData("a\r\r\nb\rc\nd", "a\n\nb\nc\nd")>]
let ``Next normalises CR and CRLF line endings to LF`` (input: string, expected: string) =
    use stream = streamOf input

    Assert.Equal(expected, readAll stream)

[<Fact>]
let ``Pushed back runes are not checked a second time`` () =
    let errors = ResizeArray<ParseError>()

    use input =
        new InputStream(new MemoryStream(Encoding.UTF8.GetBytes "\u0001x"), errors.Add)

    let control = Rune 0x1

    Assert.Equal(Codepoint control, input.Next())
    Assert.Equal<ParseError>([ ParseError.ControlCharacterInInputStream ], errors)

    input.PushBack control

    Assert.Equal(Codepoint control, input.Next())
    Assert.Equal(Codepoint(Rune 'x'), input.Next())
    Assert.Equal<ParseError>([ ParseError.ControlCharacterInInputStream ], errors)

[<Fact>]
let ``Next returns one rune per supplementary character`` () =
    use input = streamOf "\U0001F600\U0010FFFFx"

    Assert.Equal(Codepoint(Rune 0x1F600), input.Next())
    Assert.Equal(Codepoint(Rune 0x10FFFF), input.Next())
    Assert.Equal(Codepoint(Rune 'x'), input.Next())
    Assert.Equal(EOF, input.Next())

[<Theory>]
[<InlineData("00D8", "\uFFFD")>]
[<InlineData("00D87800", "\uFFFDx")>]
[<InlineData("00DC7800", "\uFFFDx")>]
let ``Next replaces unpaired surrogates in BOM-marked UTF-16LE input`` (payload: string, expected: string) =
    let bytes = System.Convert.FromHexString("FFFE" + payload)
    use input = new InputStream(new MemoryStream(bytes), ignore)

    Assert.Equal(expected, readAll input)


[<Fact>]
let ``Peek works`` () =
    use input = streamOf "abc"

    Assert.Equal(Codepoint(Rune 'a'), input.Peek())
    Assert.Equal(Codepoint(Rune 'a'), input.Peek())
    Assert.Equal(Codepoint(Rune 'a'), input.Next())
    Assert.Equal(Codepoint(Rune 'b'), input.Next())
    Assert.Equal(Codepoint(Rune 'c'), input.Peek())
    Assert.Equal(Codepoint(Rune 'c'), input.Next())
    Assert.Equal(EOF, input.Peek())
    Assert.Equal(EOF, input.Next())


[<Fact>]
let ``Match works`` () =
    use input = streamOf "HelloWorld"

    Assert.True(input.Match("Hello", false))
    Assert.Equal(Codepoint(Rune 'W'), input.Next())

[<Fact>]
let ``Match correctly fails`` () =
    use input = streamOf "Goodbye"

    Assert.False(input.Match("Hello", false))
    Assert.Equal(Codepoint(Rune 'G'), input.Next())

module InputStreamTests

open System.IO
open System.Text
open NUnit.Framework
open Hello.Parsing

let private streamOf (s: string) =
    new InputStream(new MemoryStream(Encoding.UTF8.GetBytes s), ignore)

[<Test>]
let ``Next returns code points in order then None`` () =
    use input = streamOf "ab"

    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'a')))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'b')))
    Assert.That(input.Next(), Is.EqualTo(None))

[<Test>]
let ``PushBack returns pushed runes before the stream, last in first out`` () =
    use input = streamOf "c"
    input.PushBack(Rune 'a')
    input.PushBack(Rune 'b')

    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'b')))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'a')))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'c')))

let private readAll (input: InputStream) =
    let rec loop (acc: StringBuilder) =
        match input.Next() with
        | Some rune -> loop (acc.Append(rune.ToString()))
        | None -> acc.ToString()

    loop (StringBuilder())

[<TestCase("a\nb", "a\nb")>]
[<TestCase("a\rb", "a\nb")>]
[<TestCase("a\r\nb", "a\nb")>]
[<TestCase("\r", "\n")>]
[<TestCase("\r\n", "\n")>]
[<TestCase("\n\r", "\n\n")>]
[<TestCase("\n\n", "\n\n")>]
[<TestCase("\r\r", "\n\n")>]
[<TestCase("\r\r\n", "\n\n")>]
[<TestCase("\r\n\r", "\n\n")>]
[<TestCase("\r\n\n", "\n\n")>]
[<TestCase("\n\r\n", "\n\n")>]
[<TestCase("\r\n\r\n", "\n\n")>]
[<TestCase("\r\r\r", "\n\n\n")>]
[<TestCase("a\r\r\nb\rc\nd", "a\n\nb\nc\nd")>]
let ``Next normalises CR and CRLF line endings to LF`` (input: string, expected: string) =
    use stream = streamOf input

    Assert.That(readAll stream, Is.EqualTo(expected))

[<Test>]
let ``Pushed back runes are not checked a second time`` () =
    let errors = ResizeArray<ParseError>()

    use input =
        new InputStream(new MemoryStream(Encoding.UTF8.GetBytes "\u0001x"), errors.Add)

    let control = Rune 0x1

    Assert.That(input.Next(), Is.EqualTo(Some control))
    Assert.That(Array.ofSeq errors, Is.EqualTo<ParseError>([| ParseError.ControlCharacterInInputStream |]))

    input.PushBack control

    Assert.That(input.Next(), Is.EqualTo(Some control))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'x')))
    Assert.That(Array.ofSeq errors, Is.EqualTo<ParseError>([| ParseError.ControlCharacterInInputStream |]))

[<Test>]
let ``Next returns one rune per supplementary character`` () =
    use input = streamOf "\U0001F600\U0010FFFFx"

    Assert.That(input.Next(), Is.EqualTo(Some(Rune 0x1F600)))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 0x10FFFF)))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'x')))
    Assert.That(input.Next(), Is.EqualTo(None))

[<TestCase("00D8", "\uFFFD")>]
[<TestCase("00D87800", "\uFFFDx")>]
[<TestCase("00DC7800", "\uFFFDx")>]
let ``Next replaces unpaired surrogates in BOM-marked UTF-16LE input`` (payload: string, expected: string) =
    let bytes = System.Convert.FromHexString("FFFE" + payload)
    use input = new InputStream(new MemoryStream(bytes), ignore)

    Assert.That(readAll input, Is.EqualTo(expected))


[<Test>]
let ``Peek works`` () =
    use input = streamOf "abc"

    Assert.That(input.Peek(), Is.EqualTo(Some(Rune 'a')))
    Assert.That(input.Peek(), Is.EqualTo(Some(Rune 'a')))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'a')))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'b')))
    Assert.That(input.Peek(), Is.EqualTo(Some(Rune 'c')))
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'c')))
    Assert.That(input.Peek(), Is.EqualTo(None))
    Assert.That(input.Next(), Is.EqualTo(None))


[<Test>]
let ``Match works`` () =
    use input = streamOf "HelloWorld"

    Assert.That(input.Match("Hello", false), Is.True)
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'W')))

[<Test>]
let ``Match correctly fails`` () =
    use input = streamOf "Goodbye"

    Assert.That(input.Match("Hello", false), Is.False)
    Assert.That(input.Next(), Is.EqualTo(Some(Rune 'G')))

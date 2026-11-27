namespace Hello.Parsing

open System.Text

type Attribute = { Name: string; Value: string }

type Token =
    | Doctype of name: string option * publicId: string option * systemId: string option * forceQuirks: bool
    | StartTag of name: string * attributes: Attribute list * selfClosing: bool
    | EndTag of name: string
    | Comment of string
    | Character of Rune
    | EndOfFile

module Codepoint =
    let Ampersand = Rune 0x26
    let ExclamationMark = Rune 0x21
    let LessThan = Rune 0x3C
    let Null = Rune 0x0
    let QuestionMark = Rune 0x3F
    let Solidus = Rune 0x2F

type private Step =
    | Next of (unit -> Step)
    | Done

type Tokenizer(input: InputByteStream, onError: ParseError -> unit, onToken: Token -> unit) =

    // locals
    let tempBuffer = StringBuilder()

    // Tests
    let isASCIIAlpha (c: Rune) =
        c >= Rune 'A' && c <= Rune 'Z' || c >= Rune 'a' && c <= Rune 'z'

    // Emit
    let EmitEof () = onToken EndOfFile
    let EmitCharacter (c: Rune) = onToken (Character c)

    // States
    let rec CharacterReferenceState (resume: unit -> Step) () : Step =
        failwith "CharacterReferenceState Not Implemented"
    and DataState () : Step =
        match input.Next() with
        | ValueNone ->
            EmitEof()
            Done
        | ValueSome c ->
            if c = Codepoint.Ampersand then
                Next(CharacterReferenceState DataState)
            elif c = Codepoint.LessThan then
                Next TagOpenState
            elif c = Codepoint.Null then
                onError ParseError.UnexpectedNullCharacter
                EmitCharacter(c)
                Next DataState
            else
                EmitCharacter(c)
                Next DataState

    and EndTagOpenState () : Step =
        failwith "EndTagOpenState Not Implemented"

    and MarkupDeclarationOpenState () : Step =
        failwith "MarkupDeclarationOpenState Not Implemented"

    and ProcessingInstructionOpenState () : Step =
        failwith "ProcessingInstructionOpenState Not Implemented"

    and TagNameState () : Step = failwith "TagNameState Not Implemented"

    and TagOpenState () : Step =
        match input.Next() with
        | ValueNone ->
            onError EofBeforeTagName
            EmitCharacter Codepoint.LessThan
            EmitEof()
            Done
        | ValueSome c ->
            if c = Codepoint.ExclamationMark then
                Next MarkupDeclarationOpenState
            else if c = Codepoint.Solidus then
                Next EndTagOpenState
            else if c = Codepoint.QuestionMark then
                tempBuffer.Clear() |> ignore
                Next ProcessingInstructionOpenState
            else if isASCIIAlpha c then
                input.PushBack c
                Next TagNameState
            else
                onError InvalidFirstCharacterOfTagName
                EmitCharacter Codepoint.LessThan
                input.PushBack c
                Next DataState




    member this.Run() =
        let rec loop next =
            match next () with
            | Next f -> loop f
            | Done -> ()

        loop DataState

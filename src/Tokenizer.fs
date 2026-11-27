namespace Hello.Parsing

open System.Text

type Attribute = { Name: string; Value: string }

type Token =
    | Doctype of name: string option * publicId: string option * systemId: string option * forceQuirks: bool
    | StartTag of name: StringBuilder * attributes: Attribute list * selfClosing: bool
    | EndTag of name: StringBuilder
    | Comment of string
    | Character of Rune
    | EndOfFile

type Step =
    | Stay
    | Next of (unit -> Step)
    | Done

type Tokenizer(input: InputStream, onError: ParseError -> unit, onToken: Token -> unit) =

    // locals
    let tempBuffer = StringBuilder()
    let mutable currentToken: Token option = None

    // Emit
    let EmitEof () = onToken EndOfFile
    let EmitCharacter (c: Rune) = onToken (Character c)
    let EmitToken (t: Token) = onToken t

    let (|Is|_|) (expected: Rune) item =
        match item with
        | Codepoint c when c = expected -> Some()
        | _ -> None

    let (|IsAny|_|) (expected: Rune list) item =
        match item with
        | Codepoint c when List.contains c expected -> Some c
        | _ -> None

    let (|Matches|_|) predicate item =
        match item with
        | Codepoint c when predicate c -> Some c
        | _ -> None

    // States
    let rec DataState () : Step =
        let emitAndContinue c =
            EmitCharacter c
            Stay

        match input.Next() with
        | Is Codepoint.Ampersand -> Next(CharacterReferenceState DataState)
        | Is Codepoint.LessThan -> Next TagOpenState
        | Is Codepoint.Null ->
            onError ParseError.UnexpectedNullCharacter
            emitAndContinue Codepoint.Null
        | EOF ->
            EmitEof()
            Done
        | Codepoint c -> emitAndContinue c

    and TagOpenState () : Step =
        match input.Next() with
        | Is Codepoint.ExclamationMark -> Next MarkupDeclarationOpenState
        | Is Codepoint.Solidus -> Next EndTagOpenState
        | Matches Codepoint.IsASCIIAlpha c ->
            currentToken <- Some(StartTag(StringBuilder(), [], false))
            input.PushBack c
            Next TagNameState
        | Is Codepoint.QuestionMark ->
            tempBuffer.Clear() |> ignore
            Next ProcessingInstructionOpenState
        | EOF ->
            onError EofBeforeTagName
            EmitCharacter Codepoint.LessThan
            EmitEof()
            Done
        | Codepoint c ->
            onError InvalidFirstCharacterOfTagName
            EmitCharacter Codepoint.LessThan
            input.PushBack c
            Next DataState

    and EndTagOpenState () : Step =
        failwith "EndTagOpenState Not Implemented"

    and TagNameState () : Step =
        let appendCharToTagName (c: Rune) =
            match currentToken with
            | Some(StartTag(name, _, _))
            | Some(EndTag name) -> name.Append c |> ignore
            | _ ->
                invalidOp (
                    sprintf "TagNameState: Expects current token to be either StartTag or EndTag, Got %A" currentToken
                )

        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Next BeforeAttributeNameState
        | Is Codepoint.Solidus -> Next SelfClosingStartTagState
        | Is Codepoint.GreaterThan ->
            EmitToken currentToken.Value
            Next DataState
        | Matches Codepoint.IsAsciiUpperAlpha c ->
            appendCharToTagName (Rune(c.Value + 0x20))
            Stay
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendCharToTagName Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInTag
            EmitEof()
            Done
        | Codepoint c ->
            appendCharToTagName c
            Stay

    and BeforeAttributeNameState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Next BeforeAttributeNameState
        | IsAny [ Codepoint.Solidus; Codepoint.GreaterThan ] c ->
            input.PushBack c
            Next AfterAttributeNameState
        | EOF -> Next AfterAttributeNameState
        | _ -> failwith "not ready"

    and AfterAttributeNameState () : Step =
        failwith "AfterAttributeNameState Not Implemented"

    and SelfClosingStartTagState () : Step =
        failwith "SelfClosingStartTagState Not Implemented"

    and MarkupDeclarationOpenState () : Step =
        failwith "MarkupDeclarationOpenState Not Implemented"

    and ProcessingInstructionOpenState () : Step =
        failwith "ProcessingInstructionOpenState Not Implemented"

    and CharacterReferenceState (resume: unit -> Step) () : Step =
        failwith "CharacterReferenceState Not Implemented"

    member this.Run(?initalstate) =
        let rec loop state =
            match state () with
            | Stay -> loop state
            | Next f -> loop f
            | Done -> ()

        loop (defaultArg initalstate DataState)

namespace Hello.Parsing

open System.Text

type Attribute = { Name: string; Value: string }

type Token =
    | Doctype of name: string option * publicId: string option * systemId: string option * forceQuirks: bool
    | StartTag of name: string * attributes: Attribute list * selfClosing: bool
    | EndTag of name: string * attributes: Attribute list
    | Comment of string
    | Character of Rune
    | EndOfFile

type private AttributeBuilder = { Name: StringBuilder; Value: StringBuilder }

type private TokenBuilder =
    | StartTag of name: StringBuilder
        * attributes: ResizeArray<AttributeBuilder>
        * selfClosing: bool
    | EndTag of name: StringBuilder * attributes: ResizeArray<AttributeBuilder>
    | Comment of StringBuilder

type Step =
    | Stay
    | Next of (unit -> Step)
    | Done

type Tokenizer(input: InputStream, onError: ParseError -> unit, onToken: Token -> unit) =

    // locals
    let tempBuffer = StringBuilder()
    let mutable currentToken: TokenBuilder option = None

    // Tools
    let startNewattribute () =
        match currentToken with
        | Some(StartTag(_, attributes, _))
        | Some(EndTag(_, attributes)) ->
            attributes.Add { Name = StringBuilder(); Value = StringBuilder() }
        | _ ->
            invalidOp (
                sprintf "BeforeAttributeNameState: Expected current token to be StartTag, Got %A" currentToken
            )

    let appendToAttributeName (c : Rune) =
        match currentToken with
        | Some(StartTag(_, attributes, _))
        | Some(EndTag(_, attributes)) ->
            attributes[attributes.Count - 1].Name.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AttributeNameState: Expected current token to be StartTag with attribute, Got %A" currentToken
            )

    let appendToAttributeValue (c : Rune) =
        match currentToken with
        | Some(StartTag(_, attributes, _))
        | Some(EndTag(_, attributes)) ->
            attributes[attributes.Count - 1].Value.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AttributeNameState: Expected current token to be StartTag with attribute, Got %A" currentToken
            )

    let buildAttributes (attributes: ResizeArray<AttributeBuilder>) : Attribute list =
        attributes
        |> Seq.map (fun a -> { Name = a.Name.ToString(); Value = a.Value.ToString() } : Attribute)
        |> Seq.distinctBy (fun a -> a.Name)
        |> List.ofSeq

    let setSelfClosing () =
        match currentToken with
        | Some(StartTag(name, attributes, _)) ->
            currentToken <- Some(StartTag(name, attributes, true))
        | _ ->
            invalidOp (
                sprintf "SelfClosingStartTagState: Expected current token to be StartTag, Got %A" currentToken
            )

    // Emit
    let emitEof () = onToken EndOfFile
    let emitCharacter (c: Rune) = onToken (Character c)
    let emitToken (t: TokenBuilder) =
        match t with
        | StartTag(name, attributes, selfClosing) ->
            onToken (Token.StartTag(name.ToString(), buildAttributes attributes , selfClosing))
        | EndTag (name, attributes) ->
            if (attributes.Count > 0) then
                onError ParseError.EndTagWithAttributes
            onToken (Token.EndTag(name.ToString(), buildAttributes attributes))
        | Comment comment -> onToken (Token.Comment(comment.ToString()))


    // matchers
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
            emitCharacter c
            Stay

        match input.Next() with
        | Is Codepoint.Ampersand -> Next(CharacterReferenceState DataState)
        | Is Codepoint.LessThanSign -> Next TagOpenState
        | Is Codepoint.Null ->
            onError ParseError.UnexpectedNullCharacter
            emitAndContinue Codepoint.Null
        | EOF ->
            emitEof()
            Done
        | Codepoint c -> emitAndContinue c

    and TagOpenState () : Step =
        match input.Next() with
        | Is Codepoint.ExclamationMark -> Next MarkupDeclarationOpenState
        | Is Codepoint.Solidus -> Next EndTagOpenState
        | Matches Codepoint.IsAsciiAlpha c ->
            currentToken <- Some(StartTag(StringBuilder(), ResizeArray<AttributeBuilder>(), false))
            input.PushBack c
            Next TagNameState
        | Is Codepoint.QuestionMark ->
            tempBuffer.Clear() |> ignore
            Next ProcessingInstructionOpenState
        | EOF ->
            onError EofBeforeTagName
            emitCharacter Codepoint.LessThanSign
            emitEof()
            Done
        | Codepoint c ->
            onError InvalidFirstCharacterOfTagName
            emitCharacter Codepoint.LessThanSign
            input.PushBack c
            Next DataState

    and EndTagOpenState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiAlpha c ->
            currentToken <- Some(EndTag(StringBuilder(), ResizeArray<AttributeBuilder>()))
            input.PushBack c
            Next TagNameState
        | Is Codepoint.GreaterThanSign ->
            onError MissingEndTagName
            Next DataState
        | EOF ->
            onError EofBeforeTagName
            emitCharacter Codepoint.LessThanSign
            emitCharacter Codepoint.Solidus
            emitEof()
            Done
        | Codepoint c ->
            onError InvalidFirstCharacterOfTagName
            currentToken <- Some(Comment(StringBuilder()))
            input.PushBack c
            Next BogusCommentState

    and TagNameState () : Step =
        let appendCharToTagName (c: Rune) =
            match currentToken with
            | Some(StartTag(name, _, _))
            | Some(EndTag(name, _)) -> name.Append c |> ignore
            | _ ->
                invalidOp (
                    sprintf "TagNameState: Expected current token to be either StartTag or EndTag, Got %A" currentToken
                )

        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Next BeforeAttributeNameState
        | Is Codepoint.Solidus -> Next SelfClosingStartTagState
        | Is Codepoint.GreaterThanSign ->
            emitToken currentToken.Value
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
            emitEof()
            Done
        | Codepoint c ->
            appendCharToTagName c
            Stay

    and BeforeAttributeNameState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Next BeforeAttributeNameState
        | IsAny [ Codepoint.Solidus; Codepoint.GreaterThanSign ] c ->
            input.PushBack c
            Next AfterAttributeNameState
        | EOF -> Next AfterAttributeNameState
        | Is Codepoint.EqualsSign ->
            onError UnexpectedEqualsSignBeforeAttributeName
            startNewattribute ()
            appendToAttributeName Codepoint.EqualsSign
            Next AttributeNameState
        | Codepoint c ->
            startNewattribute () |> ignore
            input.PushBack c
            Next AttributeNameState

    and AttributeNameState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace c| IsAny [ Codepoint.Solidus; Codepoint.GreaterThanSign ] c ->
            input.PushBack c
            Next AfterAttributeNameState
        | EOF -> Next AfterAttributeNameState
        | Is Codepoint.EqualsSign -> Next BeforeAttributeValueState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeName Codepoint.ReplacementChar
            Stay
        | Matches Codepoint.IsAsciiUpperAlpha c ->
            appendToAttributeName (Rune(c.Value + 0x20))
            Stay
        | IsAny [ Codepoint.QuotationMark; Codepoint.Apostrophe; Codepoint.LessThanSign ] c ->
            onError UnexpectedCharacterInAttributeName
            appendToAttributeName c
            Stay
        | Codepoint c ->
            appendToAttributeName c
            Stay

    and AfterAttributeNameState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Stay
        | Is Codepoint.Solidus -> Next SelfClosingStartTagState
        | Is Codepoint.EqualsSign -> Next BeforeAttributeValueState
        | Is Codepoint.GreaterThanSign ->
            emitToken currentToken.Value
            Next DataState
        | EOF ->
            onError EofInTag
            emitEof()
            Done
        | Codepoint c ->
            startNewattribute () |> ignore
            input.PushBack c
            Next AttributeNameState

    and BeforeAttributeValueState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Stay
        | Is Codepoint.QuotationMark -> Next AttributeValueDoubleQuotedState
        | Is Codepoint.Apostrophe -> Next AttributeValueSingleQuotedState
        | Is Codepoint.GreaterThanSign ->
            onError MissingAttributeValue
            emitToken currentToken.Value
            Next DataState
        | EOF ->
            Next AttributeValueUnquotedState
        | Codepoint c ->
            input.PushBack c
            Next AttributeValueUnquotedState

    and AttributeValueDoubleQuotedState () : Step =
        match input.Next() with
        | Is Codepoint.QuotationMark -> Next AfterAttributeValueQuotedState
        | Is Codepoint.Ampersand -> Next(CharacterReferenceState AttributeValueDoubleQuotedState)
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInTag
            emitEof()
            Done
        | Codepoint c ->
            appendToAttributeValue c
            Stay

    and AttributeValueSingleQuotedState () : Step =
        match input.Next() with
        | Is Codepoint.Apostrophe -> Next AfterAttributeValueQuotedState
        | Is Codepoint.Ampersand -> Next(CharacterReferenceState AttributeValueSingleQuotedState)
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInTag
            emitEof()
            Done
        | Codepoint c ->
            appendToAttributeValue c
            Stay

    and AttributeValueUnquotedState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Next BeforeAttributeNameState
        | Is Codepoint.Ampersand -> Next(CharacterReferenceState AttributeValueUnquotedState)
        | Is Codepoint.GreaterThanSign ->
            emitToken currentToken.Value
            Next DataState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Codepoint.ReplacementChar
            Stay
        | IsAny [ Codepoint.QuotationMark; Codepoint.Apostrophe; Codepoint.LessThanSign; Codepoint.EqualsSign; Codepoint.GraveAccent ] c->
            onError UnexpectedCharacterInUnquotedAttributeValue
            appendToAttributeValue c
            Stay
        | EOF ->
            onError EofInTag
            emitEof()
            Done
        | Codepoint c ->
            appendToAttributeValue c
            Stay

    and AfterAttributeValueQuotedState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace _ -> Next BeforeAttributeNameState
        | Is Codepoint.Solidus -> Next SelfClosingStartTagState
        | Is Codepoint.GreaterThanSign ->
            emitToken currentToken.Value
            Next DataState
        | EOF ->
            onError EofInTag
            emitEof()
            Done
        | Codepoint c ->
            onError UnexpectedCharacterInAttributeName
            input.PushBack c
            Next BeforeAttributeNameState

    and SelfClosingStartTagState () : Step =
        match input.Next() with
        | Is Codepoint.GreaterThanSign ->
            setSelfClosing ()
            emitToken currentToken.Value
            Next DataState
        | EOF ->
            onError EofInTag
            emitEof()
            Done
        | Codepoint c ->
            onError UnexpectedSolidusInTag
            input.PushBack c
            Next BeforeAttributeNameState

    and MarkupDeclarationOpenState () : Step =
        failwith "MarkupDeclarationOpenState Not Implemented"

    and ProcessingInstructionOpenState () : Step =
        failwith "ProcessingInstructionOpenState Not Implemented"

    and CharacterReferenceState (resume: unit -> Step) () : Step =
        failwith "CharacterReferenceState Not Implemented"

    and BogusCommentState () : Step =
        failwith "BogusCommentState Not Implemented"

    member this.Run(?initalstate) =
        let rec loop state =
            match state () with
            | Stay -> loop state
            | Next f -> loop f
            | Done -> ()

        loop (defaultArg initalstate DataState)

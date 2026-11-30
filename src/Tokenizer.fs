namespace Hello.Parsing

open System.Text
open System

type Attribute = { Name: string; Value: string }

type Token =
    | Character of Rune
    | Comment of string
    | Doctype of name: string option * publicId: string option * systemId: string option * forceQuirks: bool
    | EndOfFile
    | EndTag of name: string * attributes: Attribute list
    | ProcessingInstruction of target: string * data: string
    | StartTag of name: string * attributes: Attribute list * selfClosing: bool

type private AttributeBuilder =
    {
        Name: StringBuilder
        Value: StringBuilder
    }

type private TokenBuilder =
    | Comment of StringBuilder
    | Doctype of
        name: StringBuilder option *
        publicId: StringBuilder option *
        systemId: StringBuilder option *
        forceQuirks: bool
    | EndTag of name: StringBuilder * attributes: ResizeArray<AttributeBuilder> * selfClosing: bool
    | ProcessingInstruction of target: string * data: StringBuilder
    | StartTag of name: StringBuilder * attributes: ResizeArray<AttributeBuilder> * selfClosing: bool

type Step =
    | Stay
    | Switch of (unit -> Step)
    | Done

type Tokenizer(input: InputStream, onError: ParseError -> unit, onToken: Token -> (unit -> Step) option) =

    // locals
    let tempBuffer = StringBuilder()
    let mutable currentToken: TokenBuilder option = None
    let mutable characterReferenceCode: bigint = 0I

    // Helpers
    let convertTempBufferToAComment () =
        currentToken <- Some(Comment(StringBuilder("?" + tempBuffer.ToString())))

    let reconsume state c =
        input.PushBack c
        Switch state

    let reconsumeItem state c =
        match c with
        | EOF -> ()
        | Codepoint r -> input.PushBack r

        Switch state

    let digitFrom (baseChar: char) (c: Rune) = bigint (c.Value - int baseChar)

    let startNewattribute () =
        match currentToken with
        | Some(StartTag(_, attributes, _))
        | Some(EndTag(_, attributes, _)) ->
            attributes.Add
                {
                    Name = StringBuilder()
                    Value = StringBuilder()
                }
        | _ ->
            invalidOp (sprintf "BeforeAttributeNameState: Expected current token to be StartTag, Got %A" currentToken)

    let appendToAttributeName (c: Rune) =
        match currentToken with
        | Some(StartTag(_, attributes, _))
        | Some(EndTag(_, attributes, _)) -> attributes[attributes.Count - 1].Name.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AttributeNameState: Expected current token to be StartTag with attribute, Got %A" currentToken
            )

    let appendToAttributeValue (c: Rune) =
        match currentToken with
        | Some(StartTag(_, attributes, _))
        | Some(EndTag(_, attributes, _)) -> attributes[attributes.Count - 1].Value.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AttributeNameState: Expected current token to be StartTag with attribute, Got %A" currentToken
            )

    let appendToCommentData (c: Rune) =
        match currentToken with
        | Some(Comment(data)) -> data.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AppendToCommentData: Expected current token to be comment with data. Got %A" currentToken
            )

    let appendToDoctypeName (c: Rune) =
        match currentToken with
        | Some(Doctype(Some name, _, _, _)) -> name.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AppendToDoctypeName: Expected current tokne to be Doctype with name, got %A" currentToken
            )

    let appendToDoctypePublicIdentifier (c: Rune) =
        match currentToken with
        | Some(Doctype(_, Some publicId, _, _)) -> publicId.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AppendToDoctypeName: Expected current tokne to be Doctype with name, got %A" currentToken
            )

    let appendToDoctypeSystemIdentifier (c: Rune) =
        match currentToken with
        | Some(Doctype(_, _, Some systemId, _)) -> systemId.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "AppendToDoctypeName: Expected current tokne to be Doctype with name, got %A" currentToken
            )

    let appendToProccessingInstructionData (c: Rune) =
        match currentToken with
        | Some(ProcessingInstruction(_, data)) -> data.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "appendToProcessingInstructionData: Expected current token to be PI, got %A" currentToken
            )

    let setForceQuirks (f: bool) =
        match currentToken with
        | Some(Doctype(name, publicId, systemId, _)) -> currentToken <- Some(Doctype(name, publicId, systemId, f))
        | _ ->
            invalidOp (
                sprintf "AppendToDoctypeName: Expected current tokne to be Doctype with name, got %A" currentToken
            )

    let setDoctypePublicIdentifier (p: string) =
        match currentToken with
        | Some(Doctype(name, _, systemId, forceQuirks)) ->
            currentToken <- Some(Doctype(name, Some(StringBuilder p), systemId, forceQuirks))
        | _ ->
            invalidOp (sprintf "setDoctypePublicIdentifier: Expected current token to be doctype, got %A" currentToken)

    let setDoctypeSystemIdentifier (p: string) =
        match currentToken with
        | Some(Doctype(name, publicId, _, forceQuirks)) ->
            currentToken <- Some(Doctype(name, publicId, Some(StringBuilder p), forceQuirks))
        | _ ->
            invalidOp (sprintf "setDoctypePublicIdentifier: Expected current token to be doctype, got %A" currentToken)

    let setSelfClosing () =
        match currentToken with
        | Some(StartTag(name, attributes, _)) -> currentToken <- Some(StartTag(name, attributes, true))
        | Some(EndTag(name, attributes, _)) -> currentToken <- Some(EndTag(name, attributes, true))
        | _ ->
            invalidOp (sprintf "SelfClosingStartTagState: Expected current token to be StartTag, Got %A" currentToken)

    // Emit
    let emitEof () = onToken EndOfFile |> ignore

    let emitCharacter (c: Rune) = onToken (Character c) |> ignore

    let emitToken (t: TokenBuilder) =
        let stringify (sb: StringBuilder option) =
            match sb with
            | Some x -> Some(x.ToString())
            | None -> None

        let buildAttributes (attributes: ResizeArray<AttributeBuilder>) : Attribute list =

            let hasDuplicates =
                attributes
                |> Seq.countBy (fun a -> a.Name.ToString())
                |> Seq.exists (fun (_, count) -> count > 1)

            if hasDuplicates then
                onError DuplicateAttribute

            attributes
            |> Seq.map (fun a ->
                {
                    Name = a.Name.ToString()
                    Value = a.Value.ToString()
                }
                : Attribute)
            |> Seq.distinctBy (fun a -> a.Name)
            |> List.ofSeq

        match t with
        | Doctype(name, publicId, systemId, forceQuirks) ->
            onToken (Token.Doctype(stringify name, stringify publicId, stringify systemId, forceQuirks))
        | Comment comment -> onToken (Token.Comment(comment.ToString()))
        | StartTag(name, attributes, selfClosing) ->
            onToken (Token.StartTag(name.ToString(), buildAttributes attributes, selfClosing))
        | EndTag(name, attributes, selfClosing) ->
            if attributes.Count > 0 then
                onError ParseError.EndTagWithAttributes

            if selfClosing then
                onError EndTagWithTrailingSolidus

            onToken (Token.EndTag(name.ToString(), buildAttributes attributes))
        | ProcessingInstruction(target, name) -> onToken (Token.ProcessingInstruction(target, name.ToString()))

    let emitCurrentToken () =
        match currentToken with
        | Some token -> emitToken token |> ignore
        | None -> invalidOp "Someone tried to emit a token when there is no token"

    let switchAndEmitCurrentToken (next: unit -> Step) : Step =
        match currentToken with
        | Some token ->
            match emitToken token with
            | Some given -> Switch given
            | None -> Switch next
        | None -> invalidOp "Someone tried to emit a token when there is no token"

    let flushCodepointsConsumedAsCharacterReferences (emit: Rune -> unit) =
        for r in tempBuffer.ToString().EnumerateRunes() do
            emit r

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

    let (|Consume|_|) predicate item =
        match item with
        | Codepoint c when predicate c -> Some()
        | _ -> None

    // States
    let rec DataState () : Step =
        let emitAndContinue c =
            emitCharacter c
            Stay

        match input.Next() with
        | Is Codepoint.Ampersand -> Switch(CharacterReferenceState DataState emitCharacter false)
        | Is Codepoint.LessThanSign -> Switch TagOpenState
        | Is Codepoint.Null ->
            onError ParseError.UnexpectedNullCharacter
            emitAndContinue Codepoint.Null
        | EOF ->
            emitEof ()
            Done
        | Codepoint c -> emitAndContinue c

    and TagOpenState () : Step =
        match input.Next() with
        | Is Codepoint.ExclamationMark -> Switch MarkupDeclarationOpenState
        | Is Codepoint.Solidus -> Switch EndTagOpenState
        | Matches Codepoint.IsAsciiAlpha c ->
            currentToken <- Some(StartTag(StringBuilder(), ResizeArray<AttributeBuilder>(), false))
            reconsume TagNameState c
        | Is Codepoint.QuestionMark ->
            tempBuffer.Clear() |> ignore
            Switch ProcessingInstructionOpenState
        | EOF ->
            onError EofBeforeTagName
            emitCharacter Codepoint.LessThanSign
            emitEof ()
            Done
        | Codepoint c ->
            onError InvalidFirstCharacterOfTagName
            emitCharacter Codepoint.LessThanSign
            reconsume DataState c

    and EndTagOpenState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiAlpha c ->
            currentToken <- Some(EndTag(StringBuilder(), ResizeArray<AttributeBuilder>(), false))
            reconsume TagNameState c
        | Is Codepoint.GreaterThanSign ->
            onError MissingEndTagName
            Switch DataState
        | EOF ->
            onError EofBeforeTagName
            emitCharacter Codepoint.LessThanSign
            emitCharacter Codepoint.Solidus
            emitEof ()
            Done
        | Codepoint c ->
            onError InvalidFirstCharacterOfTagName
            currentToken <- Some(Comment(StringBuilder()))
            reconsume BogusCommentState c

    and TagNameState () : Step =
        let appendCharToTagName (c: Rune) =
            match currentToken with
            | Some(StartTag(name, _, _))
            | Some(EndTag(name, _, _)) -> name.Append c |> ignore
            | _ ->
                invalidOp (
                    sprintf "TagNameState: Expected current token to be either StartTag or EndTag, Got %A" currentToken
                )

        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | Is Codepoint.Solidus -> Switch SelfClosingStartTagState
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Matches Codepoint.IsAsciiUpperAlpha c ->
            appendCharToTagName (Rune(c.Value + 0x20))
            Stay
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendCharToTagName Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInTag
            emitEof ()
            Done
        | Codepoint c ->
            appendCharToTagName c
            Stay

    and BeforeAttributeNameState () : Step =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | IsAny [ Codepoint.Solidus; Codepoint.GreaterThanSign ] c -> reconsume AfterAttributeNameState c
        | EOF -> Switch AfterAttributeNameState
        | Is Codepoint.EqualsSign ->
            onError UnexpectedEqualsSignBeforeAttributeName
            startNewattribute ()
            appendToAttributeName Codepoint.EqualsSign
            Switch AttributeNameState
        | Codepoint c ->
            startNewattribute () |> ignore
            reconsume AttributeNameState c

    and AttributeNameState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace c
        | IsAny [ Codepoint.Solidus; Codepoint.GreaterThanSign ] c -> reconsume AfterAttributeNameState c
        | EOF -> Switch AfterAttributeNameState
        | Is Codepoint.EqualsSign -> Switch BeforeAttributeValueState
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
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Is Codepoint.Solidus -> Switch SelfClosingStartTagState
        | Is Codepoint.EqualsSign -> Switch BeforeAttributeValueState
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInTag
            emitEof ()
            Done
        | Codepoint c ->
            startNewattribute () |> ignore
            reconsume AttributeNameState c

    and BeforeAttributeValueState () : Step =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Is Codepoint.QuotationMark -> Switch AttributeValueDoubleQuotedState
        | Is Codepoint.Apostrophe -> Switch AttributeValueSingleQuotedState
        | Is Codepoint.GreaterThanSign ->
            onError MissingAttributeValue
            switchAndEmitCurrentToken DataState
        | EOF -> Switch AttributeValueUnquotedState
        | Codepoint c -> reconsume AttributeValueUnquotedState c

    and AttributeValueDoubleQuotedState () : Step =
        match input.Next() with
        | Is Codepoint.QuotationMark -> Switch AfterAttributeValueQuotedState
        | Is Codepoint.Ampersand ->
            Switch(CharacterReferenceState AttributeValueDoubleQuotedState appendToAttributeValue true)
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInTag
            emitEof ()
            Done
        | Codepoint c ->
            appendToAttributeValue c
            Stay

    and AttributeValueSingleQuotedState () : Step =
        match input.Next() with
        | Is Codepoint.Apostrophe -> Switch AfterAttributeValueQuotedState
        | Is Codepoint.Ampersand ->
            Switch(CharacterReferenceState AttributeValueSingleQuotedState appendToAttributeValue true)
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInTag
            emitEof ()
            Done
        | Codepoint c ->
            appendToAttributeValue c
            Stay

    and AttributeValueUnquotedState () : Step =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | Is Codepoint.Ampersand ->
            Switch(CharacterReferenceState AttributeValueUnquotedState appendToAttributeValue true)
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Codepoint.ReplacementChar
            Stay
        | IsAny [ Codepoint.QuotationMark
                  Codepoint.Apostrophe
                  Codepoint.LessThanSign
                  Codepoint.EqualsSign
                  Codepoint.GraveAccent ] c ->
            onError UnexpectedCharacterInUnquotedAttributeValue
            appendToAttributeValue c
            Stay
        | EOF ->
            onError EofInTag
            emitEof ()
            Done
        | Codepoint c ->
            appendToAttributeValue c
            Stay

    and AfterAttributeValueQuotedState () : Step =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | Is Codepoint.Solidus -> Switch SelfClosingStartTagState
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInTag
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingWhitespaceBetweenAttributes
            reconsume BeforeAttributeNameState c

    and SelfClosingStartTagState () : Step =
        match input.Next() with
        | Is Codepoint.GreaterThanSign ->
            setSelfClosing ()
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInTag
            emitEof ()
            Done
        | Codepoint c ->
            onError UnexpectedSolidusInTag
            reconsume BeforeAttributeNameState c

    and BogusCommentState () : Step =
        match input.Next() with
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | EOF ->
            emitCurrentToken ()
            emitEof ()
            Done
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToCommentData Codepoint.ReplacementChar
            Stay
        | Codepoint c ->
            appendToCommentData c
            Stay

    and MarkupDeclarationOpenState () : Step =
        if input.Match("--", false) then
            currentToken <- Some(Comment(StringBuilder()))
            Switch CommentStartState
        elif input.Match("DOCTYPE", false) then
            Switch DoctypeState
        elif input.Match("[CDATA[", true) then
            // Need to reach into the parser to get adjusted current node
            onError CdataInHtmlContent
            currentToken <- Some(Comment(StringBuilder "[CDATA["))
            Switch BogusCommentState
        else
            onError IncorrectlyOpenedComment
            currentToken <- Some(Comment(StringBuilder()))
            Switch BogusCommentState

    and CommentStartState () =
        match input.Next() with
        | Is Codepoint.HyphenMinus -> Switch CommentStartDashState
        | Is Codepoint.GreaterThanSign ->
            onError AbruptClosingOfEmptyComment
            switchAndEmitCurrentToken DataState
        | EOF -> Switch CommentState
        | Codepoint c -> reconsume CommentState c

    and CommentStartDashState () =
        match input.Next() with
        | Is Codepoint.HyphenMinus -> Switch CommentEndState
        | Is Codepoint.GreaterThanSign ->
            onError AbruptClosingOfEmptyComment
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInComment
            switchAndEmitCurrentToken DataState
        | Codepoint c ->
            appendToCommentData Codepoint.HyphenMinus
            reconsume CommentState c

    and CommentState () =
        match input.Next() with
        | Is Codepoint.LessThanSign ->
            appendToCommentData Codepoint.LessThanSign
            Switch CommentLessThanSignState
        | Is Codepoint.HyphenMinus -> Switch CommentEndDashState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToCommentData Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToCommentData c
            Stay

    and CommentLessThanSignState () =
        match input.Next() with
        | Is Codepoint.ExclamationMark ->
            appendToCommentData Codepoint.ExclamationMark
            Switch CommentLessThanSignBangState
        | Is Codepoint.LessThanSign ->
            appendToCommentData Codepoint.LessThanSign
            Stay
        | item -> reconsumeItem CommentState item

    and CommentLessThanSignBangState () =
        match input.Next() with
        | Is Codepoint.HyphenMinus -> Switch CommentLessThanSignBangDashState
        | item -> reconsumeItem CommentState item

    and CommentLessThanSignBangDashState () =
        match input.Next() with
        | Is Codepoint.HyphenMinus -> Switch CommentLessThanSignBangDashDashState
        | item -> reconsumeItem CommentEndDashState item

    and CommentLessThanSignBangDashDashState () =
        match input.Next() with
        | Is Codepoint.GreaterThanSign -> reconsume CommentEndState Codepoint.GreaterThanSign
        | EOF -> Switch CommentEndState
        | Codepoint c ->
            onError NestedComment
            reconsume CommentEndState c

    and CommentEndDashState () =
        match input.Next() with
        | Is Codepoint.HyphenMinus -> Switch CommentEndState
        | EOF ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToCommentData Codepoint.HyphenMinus
            reconsume CommentState c

    and CommentEndState () =
        match input.Next() with
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Codepoint.ExclamationMark -> Switch CommentEndBangState
        | Is Codepoint.HyphenMinus ->
            appendToCommentData Codepoint.HyphenMinus
            Stay
        | EOF ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToCommentData Codepoint.HyphenMinus
            appendToCommentData Codepoint.HyphenMinus
            reconsume CommentState c

    and CommentEndBangState () =
        match input.Next() with
        | Is Codepoint.HyphenMinus ->
            appendToCommentData Codepoint.HyphenMinus
            appendToCommentData Codepoint.HyphenMinus
            appendToCommentData Codepoint.ExclamationMark
            Switch CommentEndDashState
        | Is Codepoint.GreaterThanSign ->
            onError IncorrectlyClosedComment
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToCommentData Codepoint.HyphenMinus
            appendToCommentData Codepoint.HyphenMinus
            appendToCommentData Codepoint.ExclamationMark
            reconsume CommentState c

    and ProcessingInstructionOpenState () : Step =
        match input.Next() with
        | Matches Codepoint.IsAsciiAlpha c
        | IsAny [ Codepoint.LowLine ] c -> reconsume ProcessInstructionTargetState c
        | EOF ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Codepoint c ->
            onError InvalidFirstCharacterOfProcessingInstructionTarget
            convertTempBufferToAComment ()
            reconsume BogusCommentState c

    and ProcessInstructionTargetState () =
        match input.Next() with
        | Matches Codepoint.IsAsciiWhitespace c
        | IsAny [ Codepoint.QuestionMark; Codepoint.GreaterThanSign ] c ->
            let target = tempBuffer.ToString()

            if
                target.Equals("xml", StringComparison.OrdinalIgnoreCase)
                || target.Equals("xml-stylesheet", StringComparison.OrdinalIgnoreCase)
            then
                onError DisallowedProcessingInstructionTarget
                convertTempBufferToAComment ()
                reconsume BogusCommentState c
            else
                currentToken <- Some(ProcessingInstruction(target, StringBuilder()))
                reconsume AfterProcessingInstructionTargetState c
        | Matches Codepoint.IsAsciiAlphanumeric c
        | IsAny [ Codepoint.HyphenMinus; Codepoint.LowLine ] c ->
            tempBuffer.Append c |> ignore
            Stay
        | EOF ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Codepoint c ->
            onError InvalidProcessingInstructionTarget
            convertTempBufferToAComment ()
            reconsume BogusCommentState c

    and AfterProcessingInstructionTargetState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | item -> reconsumeItem ProcessingInstructionDataState item


    and ProcessingInstructionDataState () =
        match input.Next() with
        | Is Codepoint.QuestionMark -> Switch ProcessingInstructionQuestionableState
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Codepoint c ->
            appendToProccessingInstructionData c
            Stay

    and ProcessingInstructionQuestionableState () =
        match input.Next() with
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Codepoint c ->
            appendToProccessingInstructionData Codepoint.QuestionMark
            reconsume ProcessingInstructionDataState c

    and DoctypeState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BeforeDoctypeNameState
        | Is Codepoint.GreaterThanSign -> reconsume BeforeDoctypeNameState Codepoint.GreaterThanSign
        | EOF ->
            onError EofInDoctype
            currentToken <- Some(Doctype(None, None, None, false))
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingWhitespaceBeforeDoctypeName
            reconsume BeforeDoctypeNameState c

    and BeforeDoctypeNameState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Matches Codepoint.IsAsciiUpperAlpha c ->
            currentToken <- Some(Doctype(Some(StringBuilder().Append(Rune(c.Value + 0x20))), None, None, false))
            Switch DoctypeNameState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            currentToken <- Some(Doctype(Some(StringBuilder().Append Codepoint.ReplacementChar), None, None, false))
            Switch DoctypeNameState
        | Is Codepoint.GreaterThanSign ->
            onError MissingDoctypeName
            currentToken <- Some(Doctype(None, None, None, true))
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            currentToken <- Some(Doctype(None, None, None, true))
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            let name = StringBuilder()
            name.Append c |> ignore
            currentToken <- Some(Doctype(Some name, None, None, false))
            Switch DoctypeNameState

    and DoctypeNameState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch AfterDoctypeNameState
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Matches Codepoint.IsAsciiUpperAlpha c ->
            appendToDoctypeName (Rune(c.Value + 0x20))
            Stay
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeName Codepoint.ReplacementChar
            Stay
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToDoctypeName c
            Stay

    and AfterDoctypeNameState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            input.PushBack c

            if input.Match("PUBLIC", false) then
                Switch AfterDoctypePublicKeywordState
            elif input.Match("SYSTEM", false) then
                Switch AfterDoctypeSystemKeywordState
            else
                onError InvalidCharacterSequenceAfterDoctypeName
                setForceQuirks true
                Switch BogusDoctypeState

    and AfterDoctypePublicKeywordState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BeforeDoctypePublicIdentifierState
        | Is Codepoint.QuotationMark ->
            onError MissingWhitespaceAfterDoctypePublicKeyword
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierDoubleQuotedState
        | Is Codepoint.Apostrophe ->
            onError MissingWhitespaceAfterDoctypePublicKeyword
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierSingleQuotedState
        | Is Codepoint.GreaterThanSign ->
            onError MissingDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingQuoteBeforeDoctypePublicIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and BeforeDoctypePublicIdentifierState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Is Codepoint.QuotationMark ->
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierDoubleQuotedState
        | Is Codepoint.Apostrophe ->
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierSingleQuotedState

        | Is Codepoint.GreaterThanSign ->
            onError MissingDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingQuoteBeforeDoctypePublicIdentifier
            reconsume BogusDoctypeState c

    and DoctypePublicIdentifierDoubleQuotedState () =
        match input.Next() with
        | Is Codepoint.QuotationMark -> Switch AfterDoctypePublicIdentifierState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypePublicIdentifier Codepoint.ReplacementChar
            Stay
        | Is Codepoint.GreaterThanSign ->
            onError AbruptDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToDoctypePublicIdentifier c
            Stay

    and DoctypePublicIdentifierSingleQuotedState () =
        match input.Next() with
        | Is Codepoint.Apostrophe -> Switch AfterDoctypePublicIdentifierState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypePublicIdentifier Codepoint.ReplacementChar
            Stay
        | Is Codepoint.GreaterThanSign ->
            onError AbruptDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToDoctypePublicIdentifier c
            Stay

    and AfterDoctypePublicIdentifierState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BetweenDoctypePublicAndSystemIdentifiersState
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Codepoint.QuotationMark ->
            onError MissingWhitespaceBetweenDoctypePublicAndSystemIdentifiers
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Codepoint.Apostrophe ->
            onError MissingWhitespaceBetweenDoctypePublicAndSystemIdentifiers
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and BetweenDoctypePublicAndSystemIdentifiersState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Codepoint.QuotationMark ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Codepoint.Apostrophe ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and AfterDoctypeSystemKeywordState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Switch BeforeDoctypeSystemIdentifierState
        | Is Codepoint.QuotationMark ->
            onError MissingWhitespaceAfterDoctypeSystemKeyword
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Codepoint.Apostrophe ->
            onError MissingWhitespaceAfterDoctypeSystemKeyword
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | Is Codepoint.GreaterThanSign ->
            onError MissingDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and BeforeDoctypeSystemIdentifierState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Is Codepoint.QuotationMark ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Codepoint.Apostrophe ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | Is Codepoint.GreaterThanSign ->
            onError MissingDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and DoctypeSystemIdentifierDobuleQuotedState () =
        match input.Next() with
        | Is Codepoint.QuotationMark -> Switch AfterDoctypeSystemIdentifierState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeSystemIdentifier Codepoint.ReplacementChar
            Stay
        | Is Codepoint.GreaterThanSign ->
            onError AbruptDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToDoctypeSystemIdentifier c
            Stay

    and DoctypeSystemIdentifierSingleQuotedState () =
        match input.Next() with
        | Is Codepoint.Apostrophe -> Switch AfterDoctypeSystemIdentifierState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeSystemIdentifier Codepoint.ReplacementChar
            Stay
        | Is Codepoint.GreaterThanSign ->
            onError AbruptDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            appendToDoctypeSystemIdentifier c
            Stay

    and AfterDoctypeSystemIdentifierState () =
        match input.Next() with
        | Consume Codepoint.IsAsciiWhitespace -> Stay
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | EOF ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Codepoint c ->
            onError UnexpectedCharacterAfterDoctypeSystemIdentifier
            reconsume BogusDoctypeState c

    and BogusDoctypeState () =
        match input.Next() with
        | Is Codepoint.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Codepoint.Null ->
            onError UnexpectedNullCharacter
            Stay
        | EOF ->
            emitCurrentToken ()
            emitEof ()
            Done
        | _ -> Stay

    and CharacterReferenceState (resume: unit -> Step) (emit: Rune -> unit) (inAttribute: bool) () : Step =
        tempBuffer.Clear() |> ignore
        tempBuffer.Append Codepoint.Ampersand |> ignore

        match input.Next() with
        | Matches Codepoint.IsAsciiAlphanumeric c -> reconsume (NamedCharacterReferenceState resume emit inAttribute) c
        | Is Codepoint.NumberSign ->
            tempBuffer.Append Codepoint.NumberSign |> ignore
            Switch(NumericCharacterReferenceState resume emit)
        | EOF ->
            flushCodepointsConsumedAsCharacterReferences emit
            Switch resume
        | Codepoint c ->
            flushCodepointsConsumedAsCharacterReferences emit
            reconsume resume c

    and NamedCharacterReferenceState resume emit inAttribute () : Step =

        let bestMatch, buff = Entities.matchEntity input
        tempBuffer.Append buff |> ignore

        match bestMatch with
        | Some e ->
            let wasSemi = e.Name.EndsWith(';')

            let nextIsAttributeValue =
                match input.Peek() with
                | Is Codepoint.EqualsSign
                | Consume Codepoint.IsAsciiAlphanumeric -> true
                | _ -> false

            if inAttribute && not wasSemi && nextIsAttributeValue then
                flushCodepointsConsumedAsCharacterReferences emit
            else
                if not wasSemi then
                    onError MissingSemicolonAfterCharacterReference

                tempBuffer.Clear() |> ignore
                tempBuffer.Append e.Replacement |> ignore
                flushCodepointsConsumedAsCharacterReferences emit

            Switch resume
        | None ->
            flushCodepointsConsumedAsCharacterReferences emit
            Switch(AmbiguousAmpersandState resume emit)

    and AmbiguousAmpersandState resume emit () =
        match input.Next() with
        | Matches Codepoint.IsAsciiAlphanumeric c ->
            emit c
            Stay
        | Is Codepoint.Semicolon ->
            onError UnknownNamedCharacterReference
            reconsume resume Codepoint.Semicolon
        | EOF -> Switch resume
        | Codepoint c -> reconsume resume c

    and NumericCharacterReferenceState resume emit () : Step =
        characterReferenceCode <- 0I
        tempBuffer.Clear() |> ignore

        match input.Next() with
        | IsAny [ Codepoint.LatinSmallLetterX; Codepoint.LatinCapitalLetterX ] c ->
            tempBuffer.Append c |> ignore
            Switch(HexadecimalCharacterReferenceStartState resume emit)
        | Matches Codepoint.IsAsciiDigit c -> reconsume (DecimalCharacterReferenceState resume emit) c
        | EOF ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            Switch resume
        | Codepoint c ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            reconsume resume c

    and HexadecimalCharacterReferenceStartState resume emit () =
        match input.Next() with
        | Matches Codepoint.IsAsciiHexDigit c -> reconsume (HexadecimalCharacterReferenceState resume emit) c
        | EOF ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            Switch resume
        | Codepoint c ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            reconsume resume c

    and HexadecimalCharacterReferenceState resume emit () =
        match input.Next() with
        | Matches Codepoint.IsAsciiDigit c ->
            characterReferenceCode <- characterReferenceCode * 16I + digitFrom '0' c
            Stay
        | Matches Codepoint.IsAsciiUpperHexDigit c ->
            characterReferenceCode <- characterReferenceCode * 16I + digitFrom 'A' c + 10I
            Stay
        | Matches Codepoint.IsAsciiLowerHexDigit c ->
            characterReferenceCode <- characterReferenceCode * 16I + digitFrom 'a' c + 10I
            Stay
        | Is Codepoint.Semicolon -> Switch(NumericCharacterReferenceEndState resume emit)
        | EOF ->
            onError MissingSemicolonAfterCharacterReference
            Switch(NumericCharacterReferenceEndState resume emit)
        | Codepoint c ->
            onError MissingSemicolonAfterCharacterReference
            reconsume (NumericCharacterReferenceEndState resume emit) c

    and DecimalCharacterReferenceState resume emit () =
        match input.Next() with
        | Matches Codepoint.IsAsciiDigit c ->
            characterReferenceCode <- characterReferenceCode * 10I + digitFrom '0' c
            Stay
        | Is Codepoint.Semicolon -> Switch(NumericCharacterReferenceEndState resume emit)
        | EOF ->
            onError MissingSemicolonAfterCharacterReference
            Switch(NumericCharacterReferenceEndState resume emit)
        | Codepoint c ->
            onError MissingSemicolonAfterCharacterReference
            reconsume (NumericCharacterReferenceEndState resume emit) c

    and NumericCharacterReferenceEndState resume emit () =
        // characterReferenceCode is a bigint, to handle unlimited length
        // numeric character references.
        // However, we know that unicode only goes up to 0x10FFFF, which
        // fits well inside an int. So handle out of range values here
        // and squash characterReferenceCode down to an int.

        let mutable squashed =
            if characterReferenceCode < bigint 0 || characterReferenceCode > bigint 0x10FFFF then
                onError CharacterReferenceOutsideUnicodeRange
                Codepoint.ReplacementChar.Value
            else
                int characterReferenceCode

        if squashed = 0 then
            onError NullCharacterReference
            squashed <- Codepoint.ReplacementChar.Value
        elif Codepoint.IsSurrogate squashed then
            onError SurrogateCharacterReference
            squashed <- Codepoint.ReplacementChar.Value
        elif Codepoint.IsNonCharacter(Rune squashed) then
            onError NonCharacterCharacterReference
        elif Codepoint.IsControl(Rune squashed) then
            onError ControlCharacterReference

        squashed <- Codepoint.characterReferenceMap squashed

        tempBuffer.Clear() |> ignore
        tempBuffer.Append(Rune squashed) |> ignore

        flushCodepointsConsumedAsCharacterReferences emit

        Switch resume

    member this.Run(?initalstate) =
        let rec loop state =
            match state () with
            | Stay -> loop state
            | Switch next -> loop next
            | Done -> ()

        loop (defaultArg initalstate DataState)

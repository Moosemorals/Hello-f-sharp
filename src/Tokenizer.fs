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
        | None -> ()
        | Some r -> input.PushBack r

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

            let results = ResizeArray<Attribute>()
            let seen = System.Collections.Generic.HashSet<string>()

            for attr in attributes do
                let name = attr.Name.ToString()
                let value = attr.Value.ToString()

                if seen.Contains name then
                    onError DuplicateAttribute
                else
                    seen.Add name |> ignore
                    results.Add { Name = name; Value = value }

            results |> List.ofSeq


        match t with
        | Doctype(name, publicId, systemId, forceQuirks) ->
            onToken (Token.Doctype(stringify name, stringify publicId, stringify systemId, forceQuirks))
        | Comment comment -> onToken (Token.Comment(comment.ToString()))
        | StartTag(name, attributes, selfClosing) ->
            onToken (Token.StartTag(name.ToString(), buildAttributes attributes, selfClosing))
        | EndTag(name, attributes, selfClosing) ->
            // Sigh. html5lib-tests expects the duplicate attrbute error before end tag with attributes error
            let html5LibTestWorkaround = buildAttributes attributes

            if attributes.Count > 0 then
                onError EndTagWithAttributes

            if selfClosing then
                onError EndTagWithTrailingSolidus

            onToken (Token.EndTag(name.ToString(), html5LibTestWorkaround))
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
        | Some c when c = expected -> Some()
        | _ -> None

    let (|IsAny|_|) (expected: Rune list) item =
        match item with
        | Some c when List.contains c expected -> Some c
        | _ -> None

    let (|Matches|_|) predicate item =
        match item with
        | Some c when predicate c -> Some c
        | _ -> None

    let (|Consume|_|) predicate item =
        match item with
        | Some c when predicate c -> Some()
        | _ -> None

    // States
    let rec DataState () : Step =
        let emitAndContinue c =
            emitCharacter c
            Stay

        match input.Next() with
        | Is Unicode.Ampersand -> Switch(CharacterReferenceState DataState emitCharacter false)
        | Is Unicode.LessThanSign -> Switch TagOpenState
        | Is Unicode.Null ->
            onError ParseError.UnexpectedNullCharacter
            emitAndContinue Unicode.Null
        | None ->
            emitEof ()
            Done
        | Some c -> emitAndContinue c

    and TagOpenState () : Step =
        match input.Next() with
        | Is Unicode.ExclamationMark -> Switch MarkupDeclarationOpenState
        | Is Unicode.Solidus -> Switch EndTagOpenState
        | Matches Unicode.IsAsciiAlpha c ->
            currentToken <- Some(StartTag(StringBuilder(), ResizeArray<AttributeBuilder>(), false))
            reconsume TagNameState c
        | Is Unicode.QuestionMark ->
            tempBuffer.Clear() |> ignore
            Switch ProcessingInstructionOpenState
        | None ->
            onError EofBeforeTagName
            emitCharacter Unicode.LessThanSign
            emitEof ()
            Done
        | Some c ->
            onError InvalidFirstCharacterOfTagName
            emitCharacter Unicode.LessThanSign
            reconsume DataState c

    and EndTagOpenState () : Step =
        match input.Next() with
        | Matches Unicode.IsAsciiAlpha c ->
            currentToken <- Some(EndTag(StringBuilder(), ResizeArray<AttributeBuilder>(), false))
            reconsume TagNameState c
        | Is Unicode.GreaterThanSign ->
            onError MissingEndTagName
            Switch DataState
        | None ->
            onError EofBeforeTagName
            emitCharacter Unicode.LessThanSign
            emitCharacter Unicode.Solidus
            emitEof ()
            Done
        | Some c ->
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
        | Consume Unicode.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | Is Unicode.Solidus -> Switch SelfClosingStartTagState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Matches Unicode.IsAsciiUpperAlpha c ->
            appendCharToTagName (Rune(c.Value + 0x20))
            Stay
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendCharToTagName Unicode.ReplacementChar
            Stay
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            appendCharToTagName c
            Stay

    and BeforeAttributeNameState () : Step =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | IsAny [ Unicode.Solidus; Unicode.GreaterThanSign ] c -> reconsume AfterAttributeNameState c
        | None -> Switch AfterAttributeNameState
        | Is Unicode.EqualsSign ->
            onError UnexpectedEqualsSignBeforeAttributeName
            startNewattribute ()
            appendToAttributeName Unicode.EqualsSign
            Switch AttributeNameState
        | Some c ->
            startNewattribute () |> ignore
            reconsume AttributeNameState c

    and AttributeNameState () : Step =
        match input.Next() with
        | Matches Unicode.IsAsciiWhitespace c
        | IsAny [ Unicode.Solidus; Unicode.GreaterThanSign ] c -> reconsume AfterAttributeNameState c
        | None -> Switch AfterAttributeNameState
        | Is Unicode.EqualsSign -> Switch BeforeAttributeValueState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeName Unicode.ReplacementChar
            Stay
        | Matches Unicode.IsAsciiUpperAlpha c ->
            appendToAttributeName (Rune(c.Value + 0x20))
            Stay
        | IsAny [ Unicode.QuotationMark; Unicode.Apostrophe; Unicode.LessThanSign ] c ->
            onError UnexpectedCharacterInAttributeName
            appendToAttributeName c
            Stay
        | Some c ->
            appendToAttributeName c
            Stay

    and AfterAttributeNameState () : Step =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.Solidus -> Switch SelfClosingStartTagState
        | Is Unicode.EqualsSign -> Switch BeforeAttributeValueState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            startNewattribute () |> ignore
            reconsume AttributeNameState c

    and BeforeAttributeValueState () : Step =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.QuotationMark -> Switch AttributeValueDoubleQuotedState
        | Is Unicode.Apostrophe -> Switch AttributeValueSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingAttributeValue
            switchAndEmitCurrentToken DataState
        | item -> reconsumeItem AttributeValueUnquotedState item

    and AttributeValueDoubleQuotedState () : Step =
        match input.Next() with
        | Is Unicode.QuotationMark -> Switch AfterAttributeValueQuotedState
        | Is Unicode.Ampersand ->
            Switch(CharacterReferenceState AttributeValueDoubleQuotedState appendToAttributeValue true)
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Unicode.ReplacementChar
            Stay
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            appendToAttributeValue c
            Stay

    and AttributeValueSingleQuotedState () : Step =
        match input.Next() with
        | Is Unicode.Apostrophe -> Switch AfterAttributeValueQuotedState
        | Is Unicode.Ampersand ->
            Switch(CharacterReferenceState AttributeValueSingleQuotedState appendToAttributeValue true)
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Unicode.ReplacementChar
            Stay
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            appendToAttributeValue c
            Stay

    and AttributeValueUnquotedState () : Step =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | Is Unicode.Ampersand ->
            Switch(CharacterReferenceState AttributeValueUnquotedState appendToAttributeValue true)
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToAttributeValue Unicode.ReplacementChar
            Stay
        | IsAny [ Unicode.QuotationMark
                  Unicode.Apostrophe
                  Unicode.LessThanSign
                  Unicode.EqualsSign
                  Unicode.GraveAccent ] c ->
            onError UnexpectedCharacterInUnquotedAttributeValue
            appendToAttributeValue c
            Stay
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            appendToAttributeValue c
            Stay

    and AfterAttributeValueQuotedState () : Step =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch BeforeAttributeNameState
        | Is Unicode.Solidus -> Switch SelfClosingStartTagState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            onError MissingWhitespaceBetweenAttributes
            reconsume BeforeAttributeNameState c

    and SelfClosingStartTagState () : Step =
        match input.Next() with
        | Is Unicode.GreaterThanSign ->
            setSelfClosing ()
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            onError UnexpectedSolidusInTag
            reconsume BeforeAttributeNameState c

    and BogusCommentState () : Step =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | None ->
            emitCurrentToken ()
            emitEof ()
            Done
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToCommentData Unicode.ReplacementChar
            Stay
        | Some c ->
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
        | Is Unicode.HyphenMinus -> Switch CommentStartDashState
        | Is Unicode.GreaterThanSign ->
            onError AbruptClosingOfEmptyComment
            switchAndEmitCurrentToken DataState
        | item -> reconsumeItem CommentState item

    and CommentStartDashState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch CommentEndState
        | Is Unicode.GreaterThanSign ->
            onError AbruptClosingOfEmptyComment
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInComment
            switchAndEmitCurrentToken DataState
        | Some c ->
            appendToCommentData Unicode.HyphenMinus
            reconsume CommentState c

    and CommentState () =
        match input.Next() with
        | Is Unicode.LessThanSign ->
            appendToCommentData Unicode.LessThanSign
            Switch CommentLessThanSignState
        | Is Unicode.HyphenMinus -> Switch CommentEndDashState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToCommentData Unicode.ReplacementChar
            Stay
        | None ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToCommentData c
            Stay

    and CommentLessThanSignState () =
        match input.Next() with
        | Is Unicode.ExclamationMark ->
            appendToCommentData Unicode.ExclamationMark
            Switch CommentLessThanSignBangState
        | Is Unicode.LessThanSign ->
            appendToCommentData Unicode.LessThanSign
            Stay
        | item -> reconsumeItem CommentState item

    and CommentLessThanSignBangState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch CommentLessThanSignBangDashState
        | item -> reconsumeItem CommentState item

    and CommentLessThanSignBangDashState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch CommentLessThanSignBangDashDashState
        | item -> reconsumeItem CommentEndDashState item

    and CommentLessThanSignBangDashDashState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> reconsume CommentEndState Unicode.GreaterThanSign
        | None -> Switch CommentEndState
        | Some c ->
            onError NestedComment
            reconsume CommentEndState c

    and CommentEndDashState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch CommentEndState
        | None ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToCommentData Unicode.HyphenMinus
            reconsume CommentState c

    and CommentEndState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Unicode.ExclamationMark -> Switch CommentEndBangState
        | Is Unicode.HyphenMinus ->
            appendToCommentData Unicode.HyphenMinus
            Stay
        | None ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.HyphenMinus
            reconsume CommentState c

    and CommentEndBangState () =
        match input.Next() with
        | Is Unicode.HyphenMinus ->
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.ExclamationMark
            Switch CommentEndDashState
        | Is Unicode.GreaterThanSign ->
            onError IncorrectlyClosedComment
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.ExclamationMark
            reconsume CommentState c

    and ProcessingInstructionOpenState () : Step =
        match input.Next() with
        | Matches Unicode.IsAsciiAlpha c
        | IsAny [ Unicode.LowLine ] c -> reconsume ProcessInstructionTargetState c
        | None ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Some c ->
            onError InvalidFirstCharacterOfProcessingInstructionTarget
            convertTempBufferToAComment ()
            reconsume BogusCommentState c

    and ProcessInstructionTargetState () =
        match input.Next() with
        | Matches Unicode.IsAsciiWhitespace c
        | IsAny [ Unicode.QuestionMark; Unicode.GreaterThanSign ] c ->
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
        | Matches Unicode.IsAsciiAlphanumeric c
        | IsAny [ Unicode.HyphenMinus; Unicode.LowLine ] c ->
            tempBuffer.Append c |> ignore
            Stay
        | None ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Some c ->
            onError InvalidProcessingInstructionTarget
            convertTempBufferToAComment ()
            reconsume BogusCommentState c

    and AfterProcessingInstructionTargetState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | item -> reconsumeItem ProcessingInstructionDataState item


    and ProcessingInstructionDataState () =
        match input.Next() with
        | Is Unicode.QuestionMark -> Switch ProcessingInstructionQuestionableState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | None ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Some c ->
            appendToProccessingInstructionData c
            Stay

    and ProcessingInstructionQuestionableState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | None ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Some c ->
            appendToProccessingInstructionData Unicode.QuestionMark
            reconsume ProcessingInstructionDataState c

    and DoctypeState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch BeforeDoctypeNameState
        | Is Unicode.GreaterThanSign -> reconsume BeforeDoctypeNameState Unicode.GreaterThanSign
        | None ->
            onError EofInDoctype
            currentToken <- Some(Doctype(None, None, None, true))
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingWhitespaceBeforeDoctypeName
            reconsume BeforeDoctypeNameState c

    and BeforeDoctypeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Matches Unicode.IsAsciiUpperAlpha c ->
            currentToken <- Some(Doctype(Some(StringBuilder().Append(Rune(c.Value + 0x20))), None, None, false))
            Switch DoctypeNameState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            currentToken <- Some(Doctype(Some(StringBuilder().Append Unicode.ReplacementChar), None, None, false))
            Switch DoctypeNameState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypeName
            currentToken <- Some(Doctype(None, None, None, true))
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            currentToken <- Some(Doctype(None, None, None, true))
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            let name = StringBuilder()
            name.Append c |> ignore
            currentToken <- Some(Doctype(Some name, None, None, false))
            Switch DoctypeNameState

    and DoctypeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch AfterDoctypeNameState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Matches Unicode.IsAsciiUpperAlpha c ->
            appendToDoctypeName (Rune(c.Value + 0x20))
            Stay
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeName Unicode.ReplacementChar
            Stay
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypeName c
            Stay

    and AfterDoctypeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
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
        | Consume Unicode.IsAsciiWhitespace -> Switch BeforeDoctypePublicIdentifierState
        | Is Unicode.QuotationMark ->
            onError MissingWhitespaceAfterDoctypePublicKeyword
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierDoubleQuotedState
        | Is Unicode.Apostrophe ->
            onError MissingWhitespaceAfterDoctypePublicKeyword
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypePublicIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and BeforeDoctypePublicIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.QuotationMark ->
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierDoubleQuotedState
        | Is Unicode.Apostrophe ->
            setDoctypePublicIdentifier ""
            Switch DoctypePublicIdentifierSingleQuotedState

        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypePublicIdentifier
            reconsume BogusDoctypeState c

    and DoctypePublicIdentifierDoubleQuotedState () =
        match input.Next() with
        | Is Unicode.QuotationMark -> Switch AfterDoctypePublicIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypePublicIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypePublicIdentifier c
            Stay

    and DoctypePublicIdentifierSingleQuotedState () =
        match input.Next() with
        | Is Unicode.Apostrophe -> Switch AfterDoctypePublicIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypePublicIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypePublicIdentifier c
            Stay

    and AfterDoctypePublicIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch BetweenDoctypePublicAndSystemIdentifiersState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Unicode.QuotationMark ->
            onError MissingWhitespaceBetweenDoctypePublicAndSystemIdentifiers
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            onError MissingWhitespaceBetweenDoctypePublicAndSystemIdentifiers
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and BetweenDoctypePublicAndSystemIdentifiersState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Unicode.QuotationMark ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and AfterDoctypeSystemKeywordState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch BeforeDoctypeSystemIdentifierState
        | Is Unicode.QuotationMark ->
            onError MissingWhitespaceAfterDoctypeSystemKeyword
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            onError MissingWhitespaceAfterDoctypeSystemKeyword
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and BeforeDoctypeSystemIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.QuotationMark ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            setDoctypeSystemIdentifier ""
            Switch DoctypeSystemIdentifierSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume BogusDoctypeState c

    and DoctypeSystemIdentifierDobuleQuotedState () =
        match input.Next() with
        | Is Unicode.QuotationMark -> Switch AfterDoctypeSystemIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeSystemIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypeSystemIdentifier c
            Stay

    and DoctypeSystemIdentifierSingleQuotedState () =
        match input.Next() with
        | Is Unicode.Apostrophe -> Switch AfterDoctypeSystemIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeSystemIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypeSystemIdentifier c
            Stay

    and AfterDoctypeSystemIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError UnexpectedCharacterAfterDoctypeSystemIdentifier
            reconsume BogusDoctypeState c

    and BogusDoctypeState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken DataState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            Stay
        | None ->
            emitCurrentToken ()
            emitEof ()
            Done
        | _ -> Stay

    and CharacterReferenceState (resume: unit -> Step) (emit: Rune -> unit) (inAttribute: bool) () : Step =
        tempBuffer.Clear() |> ignore
        tempBuffer.Append Unicode.Ampersand |> ignore

        match input.Next() with
        | Matches Unicode.IsAsciiAlphanumeric c -> reconsume (NamedCharacterReferenceState resume emit inAttribute) c
        | Is Unicode.NumberSign ->
            tempBuffer.Append Unicode.NumberSign |> ignore
            Switch(NumericCharacterReferenceState resume emit)
        | item ->
            flushCodepointsConsumedAsCharacterReferences emit
            reconsumeItem resume item

    and NamedCharacterReferenceState resume emit inAttribute () : Step =
        let bestMatch, buff = Entities.matchEntity input

        match bestMatch with
        | Some e ->
            let wasSemi = e.Name.EndsWith(';')

            let nextIsAttributeValue =
                match input.Peek() with
                | Is Unicode.EqualsSign -> true
                | Matches Unicode.IsAsciiAlphanumeric c -> true
                | _ -> false

            if inAttribute && not wasSemi && nextIsAttributeValue then
                tempBuffer.Append buff |> ignore
                flushCodepointsConsumedAsCharacterReferences emit
            else
                if not wasSemi then
                    onError MissingSemicolonAfterCharacterReference

                let nameWithoutAmpersand = e.Name[1 .. e.Name.Length - 1]
                let trailingBuffer = buff[nameWithoutAmpersand.Length .. (buff.Length - 1)]

                tempBuffer.Clear() |> ignore
                tempBuffer.Append e.Replacement |> ignore
                tempBuffer.Append trailingBuffer |> ignore
                flushCodepointsConsumedAsCharacterReferences emit

            Switch resume
        | None ->
            tempBuffer.Append buff |> ignore
            flushCodepointsConsumedAsCharacterReferences emit
            Switch(AmbiguousAmpersandState resume emit)

    and AmbiguousAmpersandState resume emit () =
        match input.Next() with
        | Matches Unicode.IsAsciiAlphanumeric c ->
            emit c
            Stay
        | Is Unicode.Semicolon ->
            onError UnknownNamedCharacterReference
            reconsume resume Unicode.Semicolon
        | item -> reconsumeItem resume item

    and NumericCharacterReferenceState resume emit () : Step =
        characterReferenceCode <- 0I

        match input.Next() with
        | IsAny [ Unicode.LatinSmallLetterX; Unicode.LatinCapitalLetterX ] c ->
            tempBuffer.Append c |> ignore
            Switch(HexadecimalCharacterReferenceStartState resume emit)
        | Matches Unicode.IsAsciiDigit c -> reconsume (DecimalCharacterReferenceState resume emit) c
        | item ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            reconsumeItem resume item

    and HexadecimalCharacterReferenceStartState resume emit () =
        match input.Next() with
        | Matches Unicode.IsAsciiHexDigit c -> reconsume (HexadecimalCharacterReferenceState resume emit) c
        | item ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            reconsumeItem resume item

    and HexadecimalCharacterReferenceState resume emit () =
        match input.Next() with
        | Matches Unicode.IsAsciiDigit c ->
            characterReferenceCode <- characterReferenceCode * 16I + digitFrom '0' c
            Stay
        | Matches Unicode.IsAsciiUpperHexDigit c ->
            characterReferenceCode <- characterReferenceCode * 16I + digitFrom 'A' c + 10I
            Stay
        | Matches Unicode.IsAsciiLowerHexDigit c ->
            characterReferenceCode <- characterReferenceCode * 16I + digitFrom 'a' c + 10I
            Stay
        | Is Unicode.Semicolon -> Switch(NumericCharacterReferenceEndState resume emit)
        | item ->
            onError MissingSemicolonAfterCharacterReference
            reconsumeItem (NumericCharacterReferenceEndState resume emit) item

    and DecimalCharacterReferenceState resume emit () =
        match input.Next() with
        | Matches Unicode.IsAsciiDigit c ->
            characterReferenceCode <- characterReferenceCode * 10I + digitFrom '0' c
            Stay
        | Is Unicode.Semicolon -> Switch(NumericCharacterReferenceEndState resume emit)
        | item ->
            onError MissingSemicolonAfterCharacterReference
            reconsumeItem (NumericCharacterReferenceEndState resume emit) item

    and NumericCharacterReferenceEndState resume emit () =

        let squashed =
            if characterReferenceCode < bigint 0 || characterReferenceCode > bigint 0x10FFFF then
                onError CharacterReferenceOutsideUnicodeRange
                Unicode.ReplacementChar
            elif characterReferenceCode = bigint 0 then
                onError NullCharacterReference
                Unicode.ReplacementChar
            elif Unicode.IsSurrogate(int characterReferenceCode) then
                onError SurrogateCharacterReference
                Unicode.ReplacementChar
            else
                // We know by know that n is within unicode bounds and not a surrogate
                // so should be safe to cast to Rune
                let r = Rune(int characterReferenceCode)

                if Unicode.IsNonCharacter r then
                    onError NonCharacterCharacterReference
                elif
                    Unicode.CarrigeReturn = r
                    || Unicode.IsControl r && not (Unicode.IsAsciiWhitespace r)
                then
                    onError ControlCharacterReference

                Rune(Unicode.characterReferenceMap r.Value)

        tempBuffer.Clear() |> ignore

        tempBuffer.Append squashed |> ignore

        flushCodepointsConsumedAsCharacterReferences emit

        Switch resume

    member this.Run(?initalstate) =
        let rec loop state =
            match state () with
            | Stay -> loop state
            | Switch next -> loop next
            | Done -> ()

        loop (defaultArg initalstate DataState)

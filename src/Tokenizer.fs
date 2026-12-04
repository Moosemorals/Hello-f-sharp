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

    let appendToTagName (c: Rune) =
        match currentToken with
        | Some(StartTag(name, _, _))
        | Some(EndTag(name, _, _)) -> name.Append c |> ignore
        | _ ->
            invalidOp (
                sprintf "TagNameState: Expected current token to be either StartTag or EndTag, Got %A" currentToken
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

    let mutable lastStartTagEmittedName : string option = None

    let isAppropriateEndTagToken () =
        match currentToken, lastStartTagEmittedName with
        | Some(EndTag(name, _, _)), Some(lastTagName) -> name.ToString() = lastTagName
        | _ -> false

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
            lastStartTagEmittedName <- Some(name.ToString() )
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
    member this.DataState () =
        match input.Next() with
        | Is Unicode.Ampersand -> Switch(this.CharacterReferenceState this.DataState emitCharacter false)
        | Is Unicode.LessThanSign -> Switch this.TagOpenState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            emitCharacter Unicode.Null
            Stay
        | None ->
            emitEof ()
            Done
        | Some c ->
            emitCharacter c
            Stay

    member this.RCDataState () =
        match input.Next() with
        | Is Unicode.Ampersand -> Switch(this.CharacterReferenceState this.RCDataState emitCharacter false)
        | Is Unicode.LessThanSign -> Switch this.RCDataLessThanSignState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            emitCharacter Unicode.ReplacementChar
            Stay
        | None ->
            emitEof ()
            Done
        | Some c ->
            emitCharacter c
            Stay

    member this.RCDataLessThanSignState () =
        match input.Next() with
        | Is Unicode.Solidus ->
            tempBuffer.Clear() |> ignore
            Switch this.RCDataEndTagOpenState
        | other ->
            emitCharacter Unicode.LessThanSign
            reconsumeItem this.RCDataState other


    member this.RCDataEndTagOpenState () =
        match input.Next() with
        | Matches Unicode.IsAsciiAlpha c -> 
            currentToken <- Some(EndTag(StringBuilder (), ResizeArray<AttributeBuilder> (), false))
            reconsume this.RCDataEndTagNameState c
        | other ->
            emitCharacter Unicode.LessThanSign
            emitCharacter Unicode.Solidus
            reconsumeItem this.RCDataState other


    member this.RCDataEndTagNameState () =
        let anythingElse c = 
            emitCharacter Unicode.LessThanSign
            emitCharacter Unicode.Solidus
            for r in tempBuffer.ToString().EnumerateRunes() do
                emitCharacter r
            reconsumeItem this.RCDataState c

        match input.Next() with
        | Matches Unicode.IsAsciiWhitespace c ->
            if isAppropriateEndTagToken  () then
                Switch this.BeforeAttributeNameState
            else
                anythingElse( Some c)
        | Is Unicode.Solidus ->
            if isAppropriateEndTagToken () then
                Switch this.SelfClosingStartTagState
            else
                anythingElse( Some Unicode.Solidus )
        | Is Unicode.GreaterThanSign ->
            if isAppropriateEndTagToken () then
                switchAndEmitCurrentToken this.DataState
            else
                anythingElse( Some Unicode.GreaterThanSign )
        | Matches Unicode.IsAsciiUpperAlpha c ->
            appendToTagName(Rune(c.Value + 0x20))
            tempBuffer.Append c |> ignore
            Stay
        | Matches Unicode.IsAsciiLowerAlpha c ->
            appendToTagName c
            tempBuffer.Append c |> ignore
            Stay
        | other ->
            anythingElse other

    member this.TagOpenState () =
        match input.Next() with
        | Is Unicode.ExclamationMark -> Switch this.MarkupDeclarationOpenState
        | Is Unicode.Solidus -> Switch this.EndTagOpenState
        | Matches Unicode.IsAsciiAlpha c ->
            currentToken <- Some(StartTag(StringBuilder(), ResizeArray<AttributeBuilder>(), false))
            reconsume this.TagNameState c
        | Is Unicode.QuestionMark ->
            tempBuffer.Clear() |> ignore
            Switch this.ProcessingInstructionOpenState
        | None ->
            onError EofBeforeTagName
            emitCharacter Unicode.LessThanSign
            emitEof ()
            Done
        | Some c ->
            onError InvalidFirstCharacterOfTagName
            emitCharacter Unicode.LessThanSign
            reconsume this.DataState c

    member this.EndTagOpenState () =
        match input.Next() with
        | Matches Unicode.IsAsciiAlpha c ->
            currentToken <- Some(EndTag(StringBuilder(), ResizeArray<AttributeBuilder>(), false))
            reconsume this.TagNameState c
        | Is Unicode.GreaterThanSign ->
            onError MissingEndTagName
            Switch this.DataState
        | None ->
            onError EofBeforeTagName
            emitCharacter Unicode.LessThanSign
            emitCharacter Unicode.Solidus
            emitEof ()
            Done
        | Some c ->
            onError InvalidFirstCharacterOfTagName
            currentToken <- Some(Comment(StringBuilder()))
            reconsume this.BogusCommentState c

    member this.TagNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BeforeAttributeNameState
        | Is Unicode.Solidus -> Switch this.SelfClosingStartTagState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | Matches Unicode.IsAsciiUpperAlpha c ->
            appendToTagName (Rune(c.Value + 0x20))
            Stay
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToTagName Unicode.ReplacementChar
            Stay
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            appendToTagName c
            Stay

    member this.BeforeAttributeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BeforeAttributeNameState
        | IsAny [ Unicode.Solidus; Unicode.GreaterThanSign ] c -> reconsume this.AfterAttributeNameState c
        | None -> Switch this.AfterAttributeNameState
        | Is Unicode.EqualsSign ->
            onError UnexpectedEqualsSignBeforeAttributeName
            startNewattribute ()
            appendToAttributeName Unicode.EqualsSign
            Switch this.AttributeNameState
        | Some c ->
            startNewattribute () |> ignore
            reconsume this.AttributeNameState c

    member this.AttributeNameState () =
        match input.Next() with
        | Matches Unicode.IsAsciiWhitespace c
        | IsAny [ Unicode.Solidus; Unicode.GreaterThanSign ] c -> reconsume this.AfterAttributeNameState c
        | None -> Switch this.AfterAttributeNameState
        | Is Unicode.EqualsSign -> Switch this.BeforeAttributeValueState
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

    member this.AfterAttributeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.Solidus -> Switch this.SelfClosingStartTagState
        | Is Unicode.EqualsSign -> Switch this.BeforeAttributeValueState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            startNewattribute () |> ignore
            reconsume this.AttributeNameState c

    member this.BeforeAttributeValueState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.QuotationMark -> Switch this.AttributeValueDoubleQuotedState
        | Is Unicode.Apostrophe -> Switch this.AttributeValueSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingAttributeValue
            switchAndEmitCurrentToken this.DataState
        | item -> reconsumeItem this.AttributeValueUnquotedState item

    member this.AttributeValueDoubleQuotedState () =
        match input.Next() with
        | Is Unicode.QuotationMark -> Switch this.AfterAttributeValueQuotedState
        | Is Unicode.Ampersand ->
            Switch(this.CharacterReferenceState this.AttributeValueDoubleQuotedState appendToAttributeValue true)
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

    member this.AttributeValueSingleQuotedState () =
        match input.Next() with
        | Is Unicode.Apostrophe -> Switch this.AfterAttributeValueQuotedState
        | Is Unicode.Ampersand ->
            Switch(this.CharacterReferenceState this.AttributeValueSingleQuotedState appendToAttributeValue true)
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

    member this.AttributeValueUnquotedState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BeforeAttributeNameState
        | Is Unicode.Ampersand ->
            Switch(this.CharacterReferenceState this.AttributeValueUnquotedState appendToAttributeValue true)
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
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

    member this.AfterAttributeValueQuotedState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BeforeAttributeNameState
        | Is Unicode.Solidus -> Switch this.SelfClosingStartTagState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            onError MissingWhitespaceBetweenAttributes
            reconsume this.BeforeAttributeNameState c

    member this.SelfClosingStartTagState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign ->
            setSelfClosing ()
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInTag
            emitEof ()
            Done
        | Some c ->
            onError UnexpectedSolidusInTag
            reconsume this.BeforeAttributeNameState c

    member this.BogusCommentState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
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

    member this.MarkupDeclarationOpenState () =
        if input.Match("--", false) then
            currentToken <- Some(Comment(StringBuilder()))
            Switch this.CommentStartState
        elif input.Match("DOCTYPE", false) then
            Switch this.DoctypeState
        elif input.Match("[CDATA[", true) then
            // Need to reach into the parser to get adjusted current node
            onError CdataInHtmlContent
            currentToken <- Some(Comment(StringBuilder "[CDATA["))
            Switch this.BogusCommentState
        else
            onError IncorrectlyOpenedComment
            currentToken <- Some(Comment(StringBuilder()))
            Switch this.BogusCommentState

    member this.CommentStartState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch this.CommentStartDashState
        | Is Unicode.GreaterThanSign ->
            onError AbruptClosingOfEmptyComment
            switchAndEmitCurrentToken this.DataState
        | item -> reconsumeItem this.CommentState item

    member this.CommentStartDashState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch this.CommentEndState
        | Is Unicode.GreaterThanSign ->
            onError AbruptClosingOfEmptyComment
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInComment
            switchAndEmitCurrentToken this.DataState
        | Some c ->
            appendToCommentData Unicode.HyphenMinus
            reconsume this.CommentState c

    member this.CommentState () =
        match input.Next() with
        | Is Unicode.LessThanSign ->
            appendToCommentData Unicode.LessThanSign
            Switch this.CommentLessThanSignState
        | Is Unicode.HyphenMinus -> Switch this.CommentEndDashState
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

    member this.CommentLessThanSignState () =
        match input.Next() with
        | Is Unicode.ExclamationMark ->
            appendToCommentData Unicode.ExclamationMark
            Switch this.CommentLessThanSignBangState
        | Is Unicode.LessThanSign ->
            appendToCommentData Unicode.LessThanSign
            Stay
        | item -> reconsumeItem this.CommentState item

    member this.CommentLessThanSignBangState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch this.CommentLessThanSignBangDashState
        | item -> reconsumeItem this.CommentState item

    member this.CommentLessThanSignBangDashState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch this.CommentLessThanSignBangDashDashState
        | item -> reconsumeItem this.CommentEndDashState item

    member this.CommentLessThanSignBangDashDashState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> reconsume this.CommentEndState Unicode.GreaterThanSign
        | None -> Switch this.CommentEndState
        | Some c ->
            onError NestedComment
            reconsume this.CommentEndState c

    member this.CommentEndDashState () =
        match input.Next() with
        | Is Unicode.HyphenMinus -> Switch this.CommentEndState
        | None ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToCommentData Unicode.HyphenMinus
            reconsume this.CommentState c

    member this.CommentEndState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | Is Unicode.ExclamationMark -> Switch this.CommentEndBangState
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
            reconsume this.CommentState c

    member this.CommentEndBangState () =
        match input.Next() with
        | Is Unicode.HyphenMinus ->
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.ExclamationMark
            Switch this.CommentEndDashState
        | Is Unicode.GreaterThanSign ->
            onError IncorrectlyClosedComment
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInComment
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.HyphenMinus
            appendToCommentData Unicode.ExclamationMark
            reconsume this.CommentState c

    member this.ProcessingInstructionOpenState () =
        match input.Next() with
        | Matches Unicode.IsAsciiAlpha c
        | IsAny [ Unicode.LowLine ] c -> reconsume this.ProcessInstructionTargetState c
        | None ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Some c ->
            onError InvalidFirstCharacterOfProcessingInstructionTarget
            convertTempBufferToAComment ()
            reconsume this.BogusCommentState c

    member this.ProcessInstructionTargetState () =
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
                reconsume this.BogusCommentState c
            else
                currentToken <- Some(ProcessingInstruction(target, StringBuilder()))
                reconsume this.AfterProcessingInstructionTargetState c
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
            reconsume this.BogusCommentState c

    member this.AfterProcessingInstructionTargetState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | item -> reconsumeItem this.ProcessingInstructionDataState item

    member this.ProcessingInstructionDataState () =
        match input.Next() with
        | Is Unicode.QuestionMark -> Switch this.ProcessingInstructionQuestionableState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Some c ->
            appendToProccessingInstructionData c
            Stay

    member this.ProcessingInstructionQuestionableState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInProcessingInstruction
            emitEof ()
            Done
        | Some c ->
            appendToProccessingInstructionData Unicode.QuestionMark
            reconsume this.ProcessingInstructionDataState c

    member this.DoctypeState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BeforeDoctypeNameState
        | Is Unicode.GreaterThanSign -> reconsume this.BeforeDoctypeNameState Unicode.GreaterThanSign
        | None ->
            onError EofInDoctype
            currentToken <- Some(Doctype(None, None, None, true))
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingWhitespaceBeforeDoctypeName
            reconsume this.BeforeDoctypeNameState c

    member this.BeforeDoctypeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Matches Unicode.IsAsciiUpperAlpha c ->
            currentToken <- Some(Doctype(Some(StringBuilder().Append(Rune(c.Value + 0x20))), None, None, false))
            Switch this.DoctypeNameState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            currentToken <- Some(Doctype(Some(StringBuilder().Append Unicode.ReplacementChar), None, None, false))
            Switch this.DoctypeNameState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypeName
            currentToken <- Some(Doctype(None, None, None, true))
            switchAndEmitCurrentToken this.DataState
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
            Switch this.DoctypeNameState

    member this.DoctypeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.AfterDoctypeNameState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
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

    member this.AfterDoctypeNameState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            input.PushBack c

            if input.Match("PUBLIC", false) then
                Switch this.AfterDoctypePublicKeywordState
            elif input.Match("SYSTEM", false) then
                Switch this.AfterDoctypeSystemKeywordState
            else
                onError InvalidCharacterSequenceAfterDoctypeName
                setForceQuirks true
                Switch this.BogusDoctypeState

    member this.AfterDoctypePublicKeywordState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BeforeDoctypePublicIdentifierState
        | Is Unicode.QuotationMark ->
            onError MissingWhitespaceAfterDoctypePublicKeyword
            setDoctypePublicIdentifier ""
            Switch this.DoctypePublicIdentifierDoubleQuotedState
        | Is Unicode.Apostrophe ->
            onError MissingWhitespaceAfterDoctypePublicKeyword
            setDoctypePublicIdentifier ""
            Switch this.DoctypePublicIdentifierSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypePublicIdentifier
            setForceQuirks true
            reconsume this.BogusDoctypeState c

    member this.BeforeDoctypePublicIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.QuotationMark ->
            setDoctypePublicIdentifier ""
            Switch this.DoctypePublicIdentifierDoubleQuotedState
        | Is Unicode.Apostrophe ->
            setDoctypePublicIdentifier ""
            Switch this.DoctypePublicIdentifierSingleQuotedState

        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypePublicIdentifier
            reconsume this.BogusDoctypeState c

    member this.DoctypePublicIdentifierDoubleQuotedState () =
        match input.Next() with
        | Is Unicode.QuotationMark -> Switch this.AfterDoctypePublicIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypePublicIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypePublicIdentifier c
            Stay

    member this.DoctypePublicIdentifierSingleQuotedState () =
        match input.Next() with
        | Is Unicode.Apostrophe -> Switch this.AfterDoctypePublicIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypePublicIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypePublicIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypePublicIdentifier c
            Stay

    member this.AfterDoctypePublicIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BetweenDoctypePublicAndSystemIdentifiersState
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | Is Unicode.QuotationMark ->
            onError MissingWhitespaceBetweenDoctypePublicAndSystemIdentifiers
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            onError MissingWhitespaceBetweenDoctypePublicAndSystemIdentifiers
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierSingleQuotedState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume this.BogusDoctypeState c

    member this.BetweenDoctypePublicAndSystemIdentifiersState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | Is Unicode.QuotationMark ->
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierSingleQuotedState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume this.BogusDoctypeState c

    member this.AfterDoctypeSystemKeywordState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Switch this.BeforeDoctypeSystemIdentifierState
        | Is Unicode.QuotationMark ->
            onError MissingWhitespaceAfterDoctypeSystemKeyword
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            onError MissingWhitespaceAfterDoctypeSystemKeyword
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume this.BogusDoctypeState c

    member this.BeforeDoctypeSystemIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.QuotationMark ->
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierDobuleQuotedState
        | Is Unicode.Apostrophe ->
            setDoctypeSystemIdentifier ""
            Switch this.DoctypeSystemIdentifierSingleQuotedState
        | Is Unicode.GreaterThanSign ->
            onError MissingDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError MissingQuoteBeforeDoctypeSystemIdentifier
            setForceQuirks true
            reconsume this.BogusDoctypeState c

    member this.DoctypeSystemIdentifierDobuleQuotedState () =
        match input.Next() with
        | Is Unicode.QuotationMark -> Switch this.AfterDoctypeSystemIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeSystemIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypeSystemIdentifier c
            Stay

    member this.DoctypeSystemIdentifierSingleQuotedState () =
        match input.Next() with
        | Is Unicode.Apostrophe -> Switch this.AfterDoctypeSystemIdentifierState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            appendToDoctypeSystemIdentifier Unicode.ReplacementChar
            Stay
        | Is Unicode.GreaterThanSign ->
            onError AbruptDoctypeSystemIdentifier
            setForceQuirks true
            switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            appendToDoctypeSystemIdentifier c
            Stay

    member this.AfterDoctypeSystemIdentifierState () =
        match input.Next() with
        | Consume Unicode.IsAsciiWhitespace -> Stay
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | None ->
            onError EofInDoctype
            setForceQuirks true
            emitCurrentToken ()
            emitEof ()
            Done
        | Some c ->
            onError UnexpectedCharacterAfterDoctypeSystemIdentifier
            reconsume this.BogusDoctypeState c

    member this.BogusDoctypeState () =
        match input.Next() with
        | Is Unicode.GreaterThanSign -> switchAndEmitCurrentToken this.DataState
        | Is Unicode.Null ->
            onError UnexpectedNullCharacter
            Stay
        | None ->
            emitCurrentToken ()
            emitEof ()
            Done
        | _ -> Stay

    member this.CharacterReferenceState (resume: unit -> Step) (emit: Rune -> unit) (inAttribute: bool) () =
        tempBuffer.Clear() |> ignore
        tempBuffer.Append Unicode.Ampersand |> ignore

        match input.Next() with
        | Matches Unicode.IsAsciiAlphanumeric c -> reconsume (this.NamedCharacterReferenceState resume emit inAttribute) c
        | Is Unicode.NumberSign ->
            tempBuffer.Append Unicode.NumberSign |> ignore
            Switch(this.NumericCharacterReferenceState resume emit)
        | item ->
            flushCodepointsConsumedAsCharacterReferences emit
            reconsumeItem resume item

    member this.NamedCharacterReferenceState resume emit inAttribute () =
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
            Switch(this.AmbiguousAmpersandState resume emit)

    member this.AmbiguousAmpersandState resume emit () =
        match input.Next() with
        | Matches Unicode.IsAsciiAlphanumeric c ->
            emit c
            Stay
        | Is Unicode.Semicolon ->
            onError UnknownNamedCharacterReference
            reconsume resume Unicode.Semicolon
        | item -> reconsumeItem resume item

    member this.NumericCharacterReferenceState resume emit () =
        characterReferenceCode <- 0I

        match input.Next() with
        | IsAny [ Unicode.LatinSmallLetterX; Unicode.LatinCapitalLetterX ] c ->
            tempBuffer.Append c |> ignore
            Switch(this.HexadecimalCharacterReferenceStartState resume emit)
        | Matches Unicode.IsAsciiDigit c -> reconsume (this.DecimalCharacterReferenceState resume emit) c
        | item ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            reconsumeItem resume item

    member this.HexadecimalCharacterReferenceStartState resume emit () =
        match input.Next() with
        | Matches Unicode.IsAsciiHexDigit c -> reconsume (this.HexadecimalCharacterReferenceState resume emit) c
        | item ->
            onError AbsenceOfDigitsInNumericCharacterReference
            flushCodepointsConsumedAsCharacterReferences emit
            reconsumeItem resume item

    member this.HexadecimalCharacterReferenceState resume emit () =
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
        | Is Unicode.Semicolon -> Switch(this.NumericCharacterReferenceEndState resume emit)
        | item ->
            onError MissingSemicolonAfterCharacterReference
            reconsumeItem (this.NumericCharacterReferenceEndState resume emit) item

    member this.DecimalCharacterReferenceState resume emit () =
        match input.Next() with
        | Matches Unicode.IsAsciiDigit c ->
            characterReferenceCode <- characterReferenceCode * 10I + digitFrom '0' c
            Stay
        | Is Unicode.Semicolon -> Switch(this.NumericCharacterReferenceEndState resume emit)
        | item ->
            onError MissingSemicolonAfterCharacterReference
            reconsumeItem (this.NumericCharacterReferenceEndState resume emit) item

    member this.NumericCharacterReferenceEndState resume emit () =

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
                // We know by know that n is within unicode bounds member this.not a surrogate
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

        loop (defaultArg initalstate this.DataState)

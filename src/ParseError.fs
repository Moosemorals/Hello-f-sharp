namespace Hello.Parsing

type ParseError =
    | AbsenceOfDigitsInNumericCharacterReference
    | CharacterReferenceOutsidUnicodeRange
    | ControlCharacterCharacterReference
    | ControlCharacterInInputStream
    | DupliateAttribute
    | EndTagWithAttributes
    | EofBeforeTagName
    | EofInTag
    | InvalidFirstCharacterOfTagName
    | MissingAttributeValue
    | MissingEndTagName
    | MissingSemicolonAfterCharacterReference
    | MissingWhitespaceBetweenAttributes
    | NonCharacterCharacterReference
    | NonCharacterInInputStream
    | NullCharacterReference
    | SurrogateCharacterReference
    | SurrogateInInputStream
    | UnexpectedCharacterInAttributeName
    | UnexpectedCharacterInUnquotedAttributeValue
    | UnexpectedEqualsSignBeforeAttributeName
    | UnexpectedNullCharacter
    | UnexpectedSolidusInTag
    | UnknownNamedCharacterReference

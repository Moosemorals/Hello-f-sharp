
namespace Hello.Parsing
type ParseError =
    | ControlCharacterInInputStream
    | DupliateAttribute
    | EofBeforeTagName
    | EofInTag
    | InvalidFirstCharacterOfTagName
    | MissingAttributeValue
    | MissingEndTagName
    | MissingWhitespaceBetweenAttributes
    | NonCharacterInInputStream
    | SurrogateInInputStream
    | UnexpectedCharacterInAttributeName
    | UnexpectedCharacterInUnquotedAttributeValue
    | UnexpectedEqualsSignBeforeAttributeName
    | UnexpectedNullCharacter

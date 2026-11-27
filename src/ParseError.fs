
namespace Hello.Parsing
type ParseError =
    | ControlCharacterInInputStream
    | EofBeforeTagName
    | EofInTag
    | InvalidFirstCharacterOfTagName
    | NonCharacterInInputStream
    | SurrogateInInputStream
    | UnexpectedNullCharacter

       
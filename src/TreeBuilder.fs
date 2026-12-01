
namespace Hello.Parsing

type TreeBuilder(tokenizer: Tokenizer) =

    member this.OnToken (token: Token) : Step option =
        Some(Switch tokenizer.DataState)

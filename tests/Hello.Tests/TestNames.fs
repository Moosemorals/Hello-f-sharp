module TestNames

// Ionide's Test Explorer nests tests by splitting full names on '.' and '+', even inside the argument
// list, so display names show those (and control characters) as F# \u escapes.
let displayArg (s: string) =
    s
    |> String.collect (fun c ->
        match c with
        | '.'
        | '+' -> $"\\u{int c:X4}"
        | c when System.Char.IsControl c -> $"\\u{int c:X4}"
        | c -> string c)

namespace Hello.Parsing

open System.Text

type CharacterReference =
    {
        Name: string
        Codepoints: int list
        Characters: Rune list
    }


[<RequireQualifiedAccess>]
module CharacterReference =
    open System.Collections.Generic
    open System.IO
    open System.Text.Json
    open System.Text.Json.Serialization

    type private Dto =
        {
            [<JsonPropertyName("codepoints")>]
            Codepoints: int list
            [<JsonPropertyName("characters")>]
            Characters: string
        }

    let loadEmpty () : CharacterReference list = []

    let loadFrom (path: string) : CharacterReference list =
        let json = File.ReadAllText(path)

        match JsonSerializer.Deserialize<Dictionary<string, Dto>> json with
        | null -> []
        | dtos ->
            dtos
            |> Seq.map (fun kv ->
                {
                    Name = kv.Key
                    Codepoints = kv.Value.Codepoints
                    Characters = kv.Value.Characters.EnumerateRunes() |> List.ofSeq
                })
            |> List.ofSeq
            |> List.sortBy (fun cr -> cr.Name.Length)

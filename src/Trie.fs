module Hello.Parsing.Trie

open System.Text

type Trie<'T> =
    {
        Value: 'T option
        Children: Map<Rune, Trie<'T>>
    }

let emptyTrie: Trie<'T> = { Value = None; Children = Map.empty }

module Trie =
    let rec insert (key: string) (value: 'T) (trie: Trie<'T>) : Trie<'T> =
        if key.Length = 0 then
            { trie with Value = Some value }
        else
            let c = Rune key[0]

            let child =
                trie.Children
                |> Map.tryFind c
                |> Option.defaultValue emptyTrie
                |> insert key[1..] value

            { trie with
                Children = Map.add c child trie.Children
            }

    let ofSeq (items: (string * 'T) seq) : Trie<'T> =
        items |> Seq.fold (fun t (k, v) -> insert k v t) emptyTrie

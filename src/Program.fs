open System.Text
open System.IO
open System.Collections.Generic
open Hello.Parsing

type DomNode =
    | Element of name: string * attributes: Attribute list * children: DomNode list
    | Text of System.Text.Rune
    | Comment of string

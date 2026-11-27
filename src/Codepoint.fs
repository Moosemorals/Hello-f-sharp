module Hello.Parsing.Codepoint

open System.Text
let Ampersand = Rune 0x26
let Apostrophe = Rune 0x27
let EqualsSign = Rune 0x3D
let ExclamationMark = Rune 0x21
let GraveAccent = Rune 0x60
let GreaterThanSign = Rune 0x3E
let LessThanSign = Rune 0x3C
let Null = Rune 0x0
let QuotationMark = Rune 0x22
let QuestionMark = Rune 0x3F
let ReplacementChar = Rune 0xFFFD
let Solidus = Rune 0x2F

let IsAsciiAlpha (c: Rune) =
    c >= Rune 'A' && c <= Rune 'Z' || c >= Rune 'a' && c <= Rune 'z'
let IsNull (r: Rune) = r = Rune(0x0)
let IsAsciiUpperAlpha (r: Rune) = r >= Rune 'A' && r <= Rune 'Z'
let IsAsciiWhitespace (r: Rune) =
    r = Rune 0x9 || r = Rune 0xA || r = Rune 0xC || r = Rune 0xD || r = Rune 0x20

let IsControl (r: Rune) =
    r <= Rune(0x1f) || r >= Rune(0x7f) && r <= Rune(0x9f)

let IsNonCharacter (r: Rune) =
    r >= Rune(0xfdd0) && r <= Rune(0xFDEF)
    || r = Rune(0xfffe)
    || r = Rune(0xffff)
    || r = Rune(0x1fffe)
    || r = Rune(0x1ffff)
    || r = Rune(0x2fffe)
    || r = Rune(0x2ffff)
    || r = Rune(0x3fffe)
    || r = Rune(0x3ffff)
    || r = Rune(0x4fffe)
    || r = Rune(0x4ffff)
    || r = Rune(0x5fffe)
    || r = Rune(0x5ffff)
    || r = Rune(0x6fffe)
    || r = Rune(0x6ffff)
    || r = Rune(0x7fffe)
    || r = Rune(0x7ffff)
    || r = Rune(0x8fffe)
    || r = Rune(0x8ffff)
    || r = Rune(0x9fffe)
    || r = Rune(0x9ffff)
    || r = Rune(0xafffe)
    || r = Rune(0xaffff)
    || r = Rune(0xbfffe)
    || r = Rune(0xbffff)
    || r = Rune(0xcfffe)
    || r = Rune(0xcffff)
    || r = Rune(0xdfffe)
    || r = Rune(0xdffff)
    || r = Rune(0xefffe)
    || r = Rune(0xeffff)
    || r = Rune(0xffffe)
    || r = Rune(0xfffff)
    || r = Rune(0x10fffe)
    || r = Rune(0x10ffff)

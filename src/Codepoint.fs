module Hello.Parsing.Codepoint

open System.Text
let Ampersand = Rune 0x26
let Apostrophe = Rune 0x27
let CarrigeReturn = Rune 0x0D
let EqualsSign = Rune 0x3D
let ExclamationMark = Rune 0x21
let GraveAccent = Rune 0x60
let GreaterThanSign = Rune 0x3E
let HyphenMinus = Rune 0x2D
let LatinSmallLetterX = Rune 'x'
let LatinCapitalLetterX = Rune 'X'
let LessThanSign = Rune 0x3C
let LowLine = Rune 0x5F
let Null = Rune 0x0
let NumberSign = Rune 0x23
let QuotationMark = Rune 0x22
let QuestionMark = Rune 0x3F
let ReplacementChar = Rune 0xFFFD
let Semicolon = Rune 0x3B
let Solidus = Rune 0x2F

let IsAsciiDigit (c: Rune) = c >= Rune '0' && c <= Rune '9'
let IsAsciiUpperAlpha (r: Rune) = r >= Rune 'A' && r <= Rune 'Z'
let IsAsciiLowerAlpha (r: Rune) = r >= Rune 'a' && r <= Rune 'z'

let IsAsciiAlpha (c: Rune) =
    IsAsciiUpperAlpha c || IsAsciiLowerAlpha c

let IsAsciiAlphanumeric (c: Rune) = IsAsciiDigit c || IsAsciiAlpha c
let IsAsciiUpperHexDigit (r: Rune) = r >= Rune 'A' && r <= Rune 'F'
let IsAsciiLowerHexDigit (r: Rune) = r >= Rune 'a' && r <= Rune 'f'

let IsAsciiHexDigit (c: Rune) =
    IsAsciiDigit c || IsAsciiUpperHexDigit c || IsAsciiLowerHexDigit c

let IsAsciiWhitespace (r: Rune) =
    r = Rune 0x9 || r = Rune 0xA || r = Rune 0xC || r = Rune 0xD || r = Rune 0x20

let IsNull (r: Rune) = r = Rune(0x0)

let IsControl (r: Rune) =
    r <= Rune(0x1f) || r >= Rune(0x7f) && r <= Rune(0x9f)

let IsSurrogate (r: int) = r >= 0xD800 && r <= 0xDFFF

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

let characterReferenceMap (c: int) : int =
    match c with
    | 0x80 -> 0x20AC // EURO SIGN (€)
    | 0x82 -> 0x201A // SINGLE LOW-9 QUOTATION MARK (‚)
    | 0x83 -> 0x0192 // LATIN SMALL LETTER F WITH HOOK (ƒ)
    | 0x84 -> 0x201E // DOUBLE LOW-9 QUOTATION MARK („)
    | 0x85 -> 0x2026 // HORIZONTAL ELLIPSIS (…)
    | 0x86 -> 0x2020 // DAGGER (†)
    | 0x87 -> 0x2021 // DOUBLE DAGGER (‡)
    | 0x88 -> 0x02C6 // MODIFIER LETTER CIRCUMFLEX ACCENT (ˆ)
    | 0x89 -> 0x2030 // PER MILLE SIGN (‰)
    | 0x8A -> 0x0160 // LATIN CAPITAL LETTER S WITH CARON (Š)
    | 0x8B -> 0x2039 // SINGLE LEFT-POINTING ANGLE QUOTATION MARK (‹)
    | 0x8C -> 0x0152 // LATIN CAPITAL LIGATURE OE (Œ)
    | 0x8E -> 0x017D // LATIN CAPITAL LETTER Z WITH CARON (Ž)
    | 0x91 -> 0x2018 // LEFT SINGLE QUOTATION MARK (‘)
    | 0x92 -> 0x2019 // RIGHT SINGLE QUOTATION MARK (’)
    | 0x93 -> 0x201C // LEFT DOUBLE QUOTATION MARK (“)
    | 0x94 -> 0x201D // RIGHT DOUBLE QUOTATION MARK (”)
    | 0x95 -> 0x2022 // BULLET (•)
    | 0x96 -> 0x2013 // EN DASH (–)
    | 0x97 -> 0x2014 // EM DASH (—)
    | 0x98 -> 0x02DC // SMALL TILDE (˜)
    | 0x99 -> 0x2122 // TRADE MARK SIGN (™)
    | 0x9A -> 0x0161 // LATIN SMALL LETTER S WITH CARON (š)
    | 0x9B -> 0x203A // SINGLE RIGHT-POINTING ANGLE QUOTATION MARK (›)
    | 0x9C -> 0x0153 // LATIN SMALL LIGATURE OE (œ)
    | 0x9E -> 0x017E // LATIN SMALL LETTER Z WITH CARON (ž)
    | 0x9F -> 0x0178 // LATIN CAPITAL LETTER Y WITH DIAERESIS (Ÿ)
    | _ -> c

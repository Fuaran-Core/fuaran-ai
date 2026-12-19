// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 Diametrical Ltd

namespace Fuaran.AI.Structured

open Fuaran.Core
open Fuaran.Core.Idl

/// Inclusive UTF-16 code-unit range stored as integers for Fable portability.
type internal CharRange = { Lo: int; Hi: int }

/// Normalized context-free grammar expression shared by GBNF, XGrammar, and LLGuidance emitters.
[<RequireQualifiedAccess>]
type internal CfgExpr =
    | EmptySeq
    | Literal of string
    | CharClass of negated: bool * ranges: CharRange list
    | Ref of ruleName: string
    | Seq of CfgExpr list
    | Alt of CfgExpr list
    | Opt of CfgExpr
    | Star of CfgExpr
    | Plus of CfgExpr

/// Named production rule in a normalized context-free grammar.
type internal CfgRule = { Name: string; Body: CfgExpr }

/// Pure, Fable-portable lexical character classes, bounded numeric rules, and ECMA-262 scalar patterns.
module internal StructuredLexical =

    let inline private rangeCode (lo: int) (hi: int) : CharRange = { Lo = lo; Hi = hi }

    let inline private range (lo: char) (hi: char) : CharRange = { Lo = int lo; Hi = int hi }

    let inline private single (c: char) : CharRange = { Lo = int c; Hi = int c }

    let private charClass (ranges: CharRange list) : CfgExpr = CfgExpr.CharClass(false, ranges)

    let private digit: CfgExpr = charClass [ range '0' '9' ]

    let private nonZeroDigit: CfgExpr = charClass [ range '1' '9' ]

    let private hexDigit: CfgExpr =
        charClass [ range '0' '9'; range 'a' 'f'; range 'A' 'F' ]

    let rec private repeatExact (n: int) (expr: CfgExpr) : CfgExpr list =
        if n <= 0 then [] else expr :: repeatExact (n - 1) expr

    let private repeatBetween (lo: int) (hi: int) (expr: CfgExpr) : CfgExpr =
        let required = repeatExact lo expr
        let optional = repeatExact (hi - lo) (CfgExpr.Opt expr)

        match required @ optional with
        | [] -> CfgExpr.EmptySeq
        | [ one ] -> one
        | many -> CfgExpr.Seq many

    let private digitAt (s: string) (i: int) : int = int s[i] - int '0'

    let private digitRangeExpr (lo: int) (hi: int) : CfgExpr =
        let cLo = char (int '0' + lo)
        let cHi = char (int '0' + hi)
        charClass [ range cLo cHi ]

    /// Canonical JSON double-quoted string literal for `s`.
    let jsonQuotedLiteral (s: string) : string =
        Canonical.write Rendering.CrossHost (JStr s)

    /// Inter-token whitespace production for `mode`.
    let whitespaceRule (mode: WhitespaceMode) : CfgExpr =
        match mode with
        | WhitespaceMode.Compact -> CfgExpr.EmptySeq
        | WhitespaceMode.StandardJson -> CfgExpr.Star(charClass [ single ' '; single '\t'; single '\n'; single '\r' ])

    /// Exact CFG alternation matching canonical unpadded natural numbers at most `bound`.
    let naturalAtMostCfg (bound: string) (includeZero: bool) : CfgExpr =
        let n = bound.Length

        let branches = [
            if includeZero then
                yield CfgExpr.Literal "0"
            if n >= 2 then
                yield CfgExpr.Seq [ nonZeroDigit; repeatBetween 0 (n - 2) digit ]
            for i in 0 .. n - 1 do
                let lo = if i = 0 then 1 else 0
                let hi = digitAt bound i - 1

                if hi >= lo then
                    let prefix =
                        if i = 0 then
                            []
                        else
                            [ CfgExpr.Literal(bound.Substring(0, i)) ]

                    let tail = repeatExact (n - i - 1) digit
                    yield CfgExpr.Seq(prefix @ [ digitRangeExpr lo hi ] @ tail)
            yield CfgExpr.Literal bound
        ]

        match branches with
        | [ one ] -> one
        | many -> CfgExpr.Alt many

    /// Exact CFG alternation matching canonical non-trailing-zero fractions at most `bound`.
    let fractionAtMostCfg (bound: string) : CfgExpr =
        let branches = [
            for len in 1 .. bound.Length do
                let p = bound.Substring(0, len)

                for i in 0 .. len - 1 do
                    let rest = len - i - 1
                    let lo = if rest = 0 then 1 else 0
                    let hi = digitAt p i - 1

                    if hi >= lo then
                        let prefix = if i = 0 then [] else [ CfgExpr.Literal(p.Substring(0, i)) ]

                        let suffix =
                            if rest = 0 then []
                            elif rest = 1 then [ nonZeroDigit ]
                            else repeatExact (rest - 1) digit @ [ nonZeroDigit ]

                        yield CfgExpr.Seq(prefix @ [ digitRangeExpr lo hi ] @ suffix)

                if p[len - 1] <> '0' then
                    yield CfgExpr.Literal p
        ]

        match branches with
        | [ one ] -> one
        | many -> CfgExpr.Alt many

    /// Surrogate-safe UTF-16 JSON string character and escape sequence inside double quotes.
    let jsonStringCharCfg: CfgExpr =
        let unescapedBmp =
            charClass [
                rangeCode 0x0020 0x0021
                rangeCode 0x0023 0x005B
                rangeCode 0x005D 0xD7FF
                rangeCode 0xE000 0xFFFF
            ]

        let rawSurrogatePair =
            CfgExpr.Seq [ charClass [ rangeCode 0xD800 0xDBFF ]; charClass [ rangeCode 0xDC00 0xDFFF ] ]

        let simpleEscape =
            CfgExpr.Seq [
                CfgExpr.Literal "\\"
                charClass [
                    single '"'
                    single '\\'
                    single '/'
                    single 'b'
                    single 'f'
                    single 'n'
                    single 'r'
                    single 't'
                ]
            ]

        let nonSurrogateHexEscape =
            CfgExpr.Alt [
                CfgExpr.Seq [
                    CfgExpr.Literal "\\u"
                    charClass [ range '0' '9'; range 'a' 'c'; range 'A' 'C'; range 'e' 'f'; range 'E' 'F' ]
                    hexDigit
                    hexDigit
                    hexDigit
                ]
                CfgExpr.Seq [
                    CfgExpr.Literal "\\u"
                    charClass [ single 'd'; single 'D' ]
                    charClass [ range '0' '7' ]
                    hexDigit
                    hexDigit
                ]
            ]

        let pairedSurrogateHexEscape =
            CfgExpr.Seq [
                CfgExpr.Literal "\\u"
                charClass [ single 'd'; single 'D' ]
                charClass [ single '8'; single '9'; single 'a'; single 'b'; single 'A'; single 'B' ]
                hexDigit
                hexDigit
                CfgExpr.Literal "\\u"
                charClass [ single 'd'; single 'D' ]
                charClass [ range 'c' 'f'; range 'C' 'F' ]
                hexDigit
                hexDigit
            ]

        CfgExpr.Alt [
            unescapedBmp
            rawSurrogatePair
            simpleEscape
            nonSurrogateHexEscape
            pairedSurrogateHexEscape
        ]

    /// Arbitrary well-formed JSON string literal.
    let jsonStringRule (charRuleName: string) : CfgExpr =
        CfgExpr.Seq [
            CfgExpr.Literal "\""
            CfgExpr.Star(CfgExpr.Ref charRuleName)
            CfgExpr.Literal "\""
        ]

    /// Exact 32-bit signed integer JSON token (`-2147483648 .. 2147483647`).
    let int32Cfg: CfgExpr =
        CfgExpr.Alt [
            naturalAtMostCfg "2147483647" true
            CfgExpr.Seq [ CfgExpr.Literal "-"; naturalAtMostCfg "2147483648" false ]
        ]

    /// IEEE-754 JSON float token plus Fuaran wire non-finite sentinels.
    let floatCfg: CfgExpr =
        let int53 =
            CfgExpr.Alt [
                naturalAtMostCfg "9007199254740991" true
                CfgExpr.Seq [ CfgExpr.Literal "-"; naturalAtMostCfg "9007199254740991" false ]
            ]

        let mantissaHead =
            CfgExpr.Seq [
                CfgExpr.Opt(CfgExpr.Literal "-")
                CfgExpr.Alt [ CfgExpr.Literal "0"; CfgExpr.Seq [ nonZeroDigit; repeatBetween 0 18 digit ] ]
            ]

        let fracPart = CfgExpr.Seq [ CfgExpr.Literal "."; CfgExpr.Plus digit ]

        let expMag =
            CfgExpr.Alt [
                digit
                CfgExpr.Seq [ digit; digit ]
                CfgExpr.Seq [ charClass [ single '0'; single '1'; single '2' ]; digit; digit ]
                CfgExpr.Seq [ CfgExpr.Literal "30"; charClass [ range '0' '7' ] ]
            ]

        let expPart =
            CfgExpr.Seq [
                charClass [ single 'e'; single 'E' ]
                CfgExpr.Opt(charClass [ single '+'; single '-' ])
                expMag
            ]

        let withFracOrExp =
            CfgExpr.Seq [
                mantissaHead
                CfgExpr.Alt [ CfgExpr.Seq [ fracPart; CfgExpr.Opt expPart ]; expPart ]
            ]

        CfgExpr.Alt [
            withFracOrExp
            int53
            CfgExpr.Literal "\"NaN\""
            CfgExpr.Literal "\"Infinity\""
            CfgExpr.Literal "\"-Infinity\""
        ]

    /// Exact JSON boolean token (`true` or `false`).
    let boolCfg: CfgExpr =
        CfgExpr.Alt [ CfgExpr.Literal "true"; CfgExpr.Literal "false" ]

    /// Quoted `int64` string production.
    let int64StringCfg: CfgExpr =
        CfgExpr.Seq [
            CfgExpr.Literal "\""
            CfgExpr.Alt [
                naturalAtMostCfg "9223372036854775807" true
                CfgExpr.Seq [ CfgExpr.Literal "-"; naturalAtMostCfg "9223372036854775808" false ]
            ]
            CfgExpr.Literal "\""
        ]

    /// Quoted canonical `decimal` string production.
    let decimalStringCfg: CfgExpr =
        let nonZeroWhole = CfgExpr.Seq [ nonZeroDigit; CfgExpr.Star digit ]
        let frac = CfgExpr.Seq [ CfgExpr.Literal "."; CfgExpr.Star digit; nonZeroDigit ]

        let inner =
            CfgExpr.Alt [
                CfgExpr.Seq [ CfgExpr.Literal "0"; CfgExpr.Opt frac ]
                CfgExpr.Seq [ nonZeroWhole; CfgExpr.Opt frac ]
                CfgExpr.Seq [ CfgExpr.Literal "-0"; frac ]
                CfgExpr.Seq [ CfgExpr.Literal "-"; nonZeroWhole; CfgExpr.Opt frac ]
            ]

        CfgExpr.Seq [ CfgExpr.Literal "\""; inner; CfgExpr.Literal "\"" ]

    /// Quoted canonical RFC 4648 base64 `bytes` string production.
    let bytesStringCfg: CfgExpr =
        let b64 =
            charClass [ range 'A' 'Z'; range 'a' 'z'; range '0' '9'; single '+'; single '/' ]

        let pad2Last = charClass [ single 'A'; single 'Q'; single 'g'; single 'w' ]

        let pad1Last =
            charClass (
                [
                    'A'
                    'E'
                    'I'
                    'M'
                    'Q'
                    'U'
                    'Y'
                    'c'
                    'g'
                    'k'
                    'o'
                    's'
                    'w'
                    '0'
                    '4'
                    '8'
                ]
                |> List.map single
            )

        let quad = CfgExpr.Seq [ b64; b64; b64; b64 ]

        let tail =
            CfgExpr.Opt(
                CfgExpr.Alt [
                    CfgExpr.Seq [ b64; pad2Last; CfgExpr.Literal "==" ]
                    CfgExpr.Seq [ b64; b64; pad1Last; CfgExpr.Literal "=" ]
                ]
            )

        CfgExpr.Seq [ CfgExpr.Literal "\""; CfgExpr.Star quad; tail; CfgExpr.Literal "\"" ]

    let private fraction1To7: CfgExpr =
        CfgExpr.Seq [ CfgExpr.Literal "."; repeatBetween 0 6 digit; nonZeroDigit ]

    let private hh23: CfgExpr =
        CfgExpr.Alt [
            CfgExpr.Seq [ charClass [ single '0'; single '1' ]; digit ]
            CfgExpr.Seq [ CfgExpr.Literal "2"; charClass [ range '0' '3' ] ]
        ]

    let private mmss59: CfgExpr = CfgExpr.Seq [ charClass [ range '0' '5' ]; digit ]

    /// Quoted `TimeOfDay` string production.
    let timeOfDayStringCfg: CfgExpr =
        CfgExpr.Seq [
            CfgExpr.Literal "\""
            hh23
            CfgExpr.Literal ":"
            mmss59
            CfgExpr.Literal ":"
            mmss59
            CfgExpr.Opt fraction1To7
            CfgExpr.Literal "\""
        ]

    /// Quoted `Duration` string production.
    let durationStringCfg: CfgExpr =
        let posMag =
            CfgExpr.Alt [
                CfgExpr.Seq [ naturalAtMostCfg "922337203684" true; CfgExpr.Opt fraction1To7 ]
                CfgExpr.Seq [
                    CfgExpr.Literal "922337203685"
                    CfgExpr.Opt(CfgExpr.Seq [ CfgExpr.Literal "."; fractionAtMostCfg "4775807" ])
                ]
            ]

        let negMag =
            CfgExpr.Alt [
                CfgExpr.Seq [ CfgExpr.Literal "0"; fraction1To7 ]
                CfgExpr.Seq [ naturalAtMostCfg "922337203684" false; CfgExpr.Opt fraction1To7 ]
                CfgExpr.Seq [
                    CfgExpr.Literal "922337203685"
                    CfgExpr.Opt(CfgExpr.Seq [ CfgExpr.Literal "."; fractionAtMostCfg "4775808" ])
                ]
            ]

        CfgExpr.Seq [
            CfgExpr.Literal "\""
            CfgExpr.Alt [ posMag; CfgExpr.Seq [ CfgExpr.Literal "-"; negMag ] ]
            CfgExpr.Literal "s\""
        ]

    /// Gregorian RFC 3339 `full-date` body without quotes.
    let rfc3339DateBodyCfg: CfgExpr =
        let anyYearNonZero =
            CfgExpr.Alt [
                CfgExpr.Seq [ CfgExpr.Literal "000"; nonZeroDigit ]
                CfgExpr.Seq [ CfgExpr.Literal "00"; nonZeroDigit; digit ]
                CfgExpr.Seq [ CfgExpr.Literal "0"; nonZeroDigit; digit; digit ]
                CfgExpr.Seq [ nonZeroDigit; digit; digit; digit ]
            ]

        let divBy4TwoDigitsNonZero =
            CfgExpr.Alt [
                CfgExpr.Seq [ CfgExpr.Literal "0"; charClass [ single '4'; single '8' ] ]
                CfgExpr.Seq [
                    charClass [ single '2'; single '4'; single '6'; single '8' ]
                    charClass [ single '0'; single '4'; single '8' ]
                ]
                CfgExpr.Seq [
                    charClass [ single '1'; single '3'; single '5'; single '7'; single '9' ]
                    charClass [ single '2'; single '6' ]
                ]
            ]

        let leapYear =
            CfgExpr.Alt [
                CfgExpr.Seq [ digit; digit; divBy4TwoDigitsNonZero ]
                CfgExpr.Seq [ divBy4TwoDigitsNonZero; CfgExpr.Literal "00" ]
            ]

        let day28 =
            CfgExpr.Alt [
                CfgExpr.Seq [ CfgExpr.Literal "0"; nonZeroDigit ]
                CfgExpr.Seq [ CfgExpr.Literal "1"; digit ]
                CfgExpr.Seq [ CfgExpr.Literal "2"; charClass [ range '0' '8' ] ]
            ]

        let day30 = CfgExpr.Alt [ day28; CfgExpr.Literal "29"; CfgExpr.Literal "30" ]
        let day31 = CfgExpr.Alt [ day30; CfgExpr.Literal "31" ]

        let month31 =
            CfgExpr.Alt [
                CfgExpr.Literal "01"
                CfgExpr.Literal "03"
                CfgExpr.Literal "05"
                CfgExpr.Literal "07"
                CfgExpr.Literal "08"
                CfgExpr.Literal "10"
                CfgExpr.Literal "12"
            ]

        let month30 =
            CfgExpr.Alt [
                CfgExpr.Literal "04"
                CfgExpr.Literal "06"
                CfgExpr.Literal "09"
                CfgExpr.Literal "11"
            ]

        CfgExpr.Alt [
            CfgExpr.Seq [ anyYearNonZero; CfgExpr.Literal "-"; month31; CfgExpr.Literal "-"; day31 ]
            CfgExpr.Seq [ anyYearNonZero; CfgExpr.Literal "-"; month30; CfgExpr.Literal "-"; day30 ]
            CfgExpr.Seq [ anyYearNonZero; CfgExpr.Literal "-02-"; day28 ]
            CfgExpr.Seq [ leapYear; CfgExpr.Literal "-02-29" ]
        ]

    /// Quoted `HostedFormat` production (`date`, `date-time`, `uuid`).
    let hostedFormatCfg (fmt: HostedFormat) : CfgExpr =
        match fmt with
        | HostedFormat.Date -> CfgExpr.Seq [ CfgExpr.Literal "\""; rfc3339DateBodyCfg; CfgExpr.Literal "\"" ]
        | HostedFormat.DateTime ->
            let offset =
                CfgExpr.Alt [
                    charClass [ single 'Z'; single 'z' ]
                    CfgExpr.Seq [ charClass [ single '+'; single '-' ]; hh23; CfgExpr.Literal ":"; mmss59 ]
                ]

            CfgExpr.Seq [
                CfgExpr.Literal "\""
                rfc3339DateBodyCfg
                charClass [ single 'T'; single 't' ]
                hh23
                CfgExpr.Literal ":"
                mmss59
                CfgExpr.Literal ":"
                mmss59
                CfgExpr.Opt(CfgExpr.Seq [ CfgExpr.Literal "."; CfgExpr.Plus digit ])
                offset
                CfgExpr.Literal "\""
            ]
        | HostedFormat.Uuid ->
            let h4 = repeatExact 4 hexDigit
            let h8 = repeatExact 8 hexDigit
            let h12 = repeatExact 12 hexDigit

            CfgExpr.Seq(
                [ CfgExpr.Literal "\"" ]
                @ h8
                @ [ CfgExpr.Literal "-" ]
                @ h4
                @ [ CfgExpr.Literal "-" ]
                @ h4
                @ [ CfgExpr.Literal "-" ]
                @ h4
                @ [ CfgExpr.Literal "-" ]
                @ h12
                @ [ CfgExpr.Literal "\"" ]
            )

    let private naturalAtMostRegex (bound: string) (zero: bool) : string =
        let n = bound.Length

        [
            if zero then
                yield "0"
            if n >= 2 then
                yield sprintf "[1-9][0-9]{0,%d}" (n - 2)
            for i in 0 .. n - 1 do
                let lo = if i = 0 then 1 else 0
                let hi = digitAt bound i - 1

                if hi >= lo then
                    let dc = if lo = hi then string lo else sprintf "[%d-%d]" lo hi

                    yield
                        bound.Substring(0, i)
                        + dc
                        + (if n - i - 1 > 0 then
                               sprintf "[0-9]{%d}" (n - i - 1)
                           else
                               "")
            yield bound
        ]
        |> String.concat "|"

    let private fractionAtMostRegex (bound: string) : string =
        [
            for len in 1 .. bound.Length do
                let p = bound.Substring(0, len)

                for i in 0 .. len - 1 do
                    let rest = len - i - 1
                    let lo = if rest = 0 then 1 else 0
                    let hi = digitAt p i - 1

                    if hi >= lo then
                        let dc = if lo = hi then string lo else sprintf "[%d-%d]" lo hi

                        yield
                            p.Substring(0, i)
                            + dc
                            + (if rest = 0 then ""
                               elif rest = 1 then "[1-9]"
                               else sprintf "[0-9]{%d}[1-9]" (rest - 1))

                if p[len - 1] <> '0' then
                    yield p
        ]
        |> String.concat "|"

    /// Exact ECMA-262 pattern for string-borne scalars in strict JSON Schema.
    let scalarRegexPattern (t: IdlType) : string option =
        let fraction7 = @"\.[0-9]{0,6}[1-9]"

        let duration (fractionBound: string) =
            sprintf
                "(?:(?:%s)(?:%s)?|922337203685(?:\\.(?:%s))?)s"
                (naturalAtMostRegex "922337203684" true)
                fraction7
                (fractionAtMostRegex fractionBound)

        match t with
        | TInt64 ->
            Some(
                sprintf
                    "^(?:%s|-(?:%s))$"
                    (naturalAtMostRegex "9223372036854775807" true)
                    (naturalAtMostRegex "9223372036854775808" false)
            )
        | TDecimal ->
            Some
                @"^(?:0(?:\.[0-9]*[1-9])?|[1-9][0-9]*(?:\.[0-9]*[1-9])?|-0\.[0-9]*[1-9]|-[1-9][0-9]*(?:\.[0-9]*[1-9])?)$"
        | TBytes ->
            Some @"^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/][AQgw]==|[A-Za-z0-9+/][A-Za-z0-9+/][AEIMQUYcgkosw048]=)?$"
        | TTimeOfDay -> Some(@"^(?:[01][0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9](?:" + fraction7 + ")?$")
        | TDuration ->
            let negDur =
                sprintf
                    "(?:0%s|(?:%s)(?:%s)?|922337203685(?:\\.(?:%s))?)s"
                    fraction7
                    (naturalAtMostRegex "922337203684" false)
                    fraction7
                    (fractionAtMostRegex "4775808")

            Some(sprintf "^(?:%s|-%s)$" (duration "4775807") negDur)
        | _ -> None

    /// Exact ECMA-262 pattern for `HostedFormat` in strict JSON Schema.
    let hostedFormatRegexPattern (fmt: HostedFormat) : string =
        let dateCore =
            @"(?:(?:000[1-9]|00[1-9][0-9]|0[1-9][0-9]{2}|[1-9][0-9]{3})-(?:(?:01|03|05|07|08|10|12)-(?:0[1-9]|[12][0-9]|3[01])|(?:04|06|09|11)-(?:0[1-9]|[12][0-9]|30)|02-(?:0[1-9]|1[0-9]|2[0-8]))|(?:[0-9]{2}(?:0[48]|[2468][048]|[13579][26])|(?:0[48]|[2468][048]|[13579][26])00)-02-29)"

        match fmt with
        | HostedFormat.Date -> "^" + dateCore + "$"
        | HostedFormat.DateTime ->
            "^"
            + dateCore
            + @"[Tt](?:[01][0-9]|2[0-3]):[0-5][0-9]:[0-5][0-9](?:\.[0-9]+)?(?:[Zz]|[+-](?:[01][0-9]|2[0-3]):[0-5][0-9])$"
        | HostedFormat.Uuid -> @"^[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}$"

## Strict RFC 8259 JSON parser and compact serializer.

import result;
import text;

## Key-value entry inside a JSON object.
pub type Member {
    pub field key: Str;
    pub field value: Value;
}

## Structured JSON value (also shared by `toml`).
pub type Value {
    cases {
        Null;
        Flag { pub field value: Bool; }
        Integer { pub field value: Int; }
        Decimal { pub field raw: Str; }
        Text { pub field value: Str; }
        Array { pub field items: List[Value]; }
        Object { pub field members: List[Member]; }
    }
}

## Looks up the last member matching `key` in an object member list.
pub fn object_get(members: List[Member], key: Str) -> Option[Value] {
    List.fold_left[Member, Option[Value]](
        (found, m) => if m.key == key { Option[Value].Some { value: m.value } } else { found },
        Option[Value].None {},
        members
    )
}

type Token {
    cases {
        LBrace;
        RBrace;
        LBracket;
        RBracket;
        Colon;
        Comma;
        Null;
        Flag { pub field value: Bool; }
        Integer { pub field value: Int; }
        Decimal { pub field raw: Str; }
        Text { pub field value: Str; }
    }
}

fn hex_value(n: Int) -> Option[Int] {
    if n >= 48, n <= 57 { Option[Int].Some { value: n - 48 } }
    else if n >= 97, n <= 102 { Option[Int].Some { value: n - 87 } }
    else if n >= 65, n <= 70 { Option[Int].Some { value: n - 55 } }
    else { Option[Int].None {} }
}

fn is_json_space(n: Int) -> Bool {
    if n == 32 { true }
    else if n == 9 { true }
    else if n == 10 { true }
    else if n == 13 { true }
    else { false }
}

type LexMode {
    cases {
        Normal;
        InString { pub field buf_rev: List[Scalar]; }
        InEscape { pub field buf_rev: List[Scalar]; }
        InUnicode {
            pub field buf_rev: List[Scalar];
            pub field left: Int;
            pub field unit: Int;
            pub field high: Option[Int];
        }
        NeedLowSlash {
            pub field buf_rev: List[Scalar];
            pub field high: Int;
        }
        NeedLowU {
            pub field buf_rev: List[Scalar];
            pub field high: Int;
        }
        InWord { pub field buf_rev: List[Scalar]; }
        InNumber { pub field buf_rev: List[Scalar]; }
    }
}

type LexAcc {
    pub field tokens_rev: List[Token];
    pub field mode: LexMode;
}

fn lex_ok(tokens_rev: List[Token], mode: LexMode) -> result.Result[LexAcc, Str] {
    result.ok[LexAcc, Str](LexAcc { tokens_rev: tokens_rev, mode: mode })
}

fn finish_word(tokens_rev: List[Token], buf_rev: List[Scalar]) -> result.Result[List[Token], Str] {
    let word = Str.from_scalars(text.reverse[Scalar](buf_rev));
    if word == "null" { result.ok[List[Token], Str](text.push[Token](Token.Null {}, tokens_rev)) }
    else if word == "true" { result.ok[List[Token], Str](text.push[Token](Token.Flag { value: true }, tokens_rev)) }
    else if word == "false" { result.ok[List[Token], Str](text.push[Token](Token.Flag { value: false }, tokens_rev)) }
    else { result.err[List[Token], Str](text.cat2("unexpected JSON token: ", word)) }
}

fn parse_signed_int(raw: Str) -> Option[Int] {
    let pair = match text.strip_prefix(raw, "-") {
        Option.Some { value: let rest } => (true, rest),
        Option.None {} => (false, raw),
    };
    let body = pair.1;
    match text.parse_nonneg_int(body) {
        Option.None {} => Option[Int].None {},
        Option.Some { value: let n } =>
            if text.both(text.not(body == "0"), text.starts_with(body, "0")) {
                Option[Int].None {}
            } else {
                Option[Int].Some { value: if pair.0 { 0 - n } else { n } }
            },
    }
}

fn is_number_cont(n: Int) -> Bool {
    if text.is_digit_code(n) { true }
    else if n == 46 { true }
    else if n == 101 { true }
    else if n == 69 { true }
    else if n == 43 { true }
    else if n == 45 { true }
    else { false }
}

fn finish_number(tokens_rev: List[Token], buf_rev: List[Scalar]) -> result.Result[List[Token], Str] {
    let raw = Str.from_scalars(text.reverse[Scalar](buf_rev));
    match parse_signed_int(raw) {
        Option.Some { value: let n } =>
            result.ok[List[Token], Str](text.push[Token](Token.Integer { value: n }, tokens_rev)),
        Option.None {} => {
            let body = match text.strip_prefix(raw, "-") {
                Option.Some { value: let rest } => rest,
                Option.None {} => raw,
            };
            let has_float_mark = text.either(
                text.contains(body, "."),
                text.either(text.contains(body, "e"), text.contains(body, "E"))
            );
            let starts_digit = match Str.scalars(body) {
                List.Item { value: let first, ... } => text.is_digit_code(Scalar.to_int(first)),
                List.Empty {} => false,
            };
            if has_float_mark, starts_digit {
                result.ok[List[Token], Str](text.push[Token](Token.Decimal { raw: raw }, tokens_rev))
            } else {
                result.err[List[Token], Str](text.cat2("invalid JSON number: ", raw))
            }
        },
    }
}

fn step_normal_scalar(tokens_rev: List[Token], c: Scalar) -> result.Result[LexAcc, Str] {
    let n = Scalar.to_int(c);
    let push_tok = (t: Token) => lex_ok(text.push[Token](t, tokens_rev), LexMode.Normal {});
    if is_json_space(n) { lex_ok(tokens_rev, LexMode.Normal {}) }
    else if n == 123 { push_tok(Token.LBrace {}) }
    else if n == 125 { push_tok(Token.RBrace {}) }
    else if n == 91 { push_tok(Token.LBracket {}) }
    else if n == 93 { push_tok(Token.RBracket {}) }
    else if n == 58 { push_tok(Token.Colon {}) }
    else if n == 44 { push_tok(Token.Comma {}) }
    else if n == 34 { lex_ok(tokens_rev, LexMode.InString { buf_rev: [] }) }
    else if text.either(n == 45, text.is_digit_code(n)) { lex_ok(tokens_rev, LexMode.InNumber { buf_rev: [c] }) }
    else if n >= 97, n <= 122 { lex_ok(tokens_rev, LexMode.InWord { buf_rev: [c] }) }
    else { result.err[LexAcc, Str]("unexpected character in JSON") }
}

fn push_escape_code(code: Int, tokens_rev: List[Token], buf_rev: List[Scalar]) -> result.Result[LexAcc, Str] {
    match Scalar.try_from_int(code) {
        Option.Some { value: let sc } => lex_ok(tokens_rev, LexMode.InString { buf_rev: text.push[Scalar](sc, buf_rev) }),
        Option.None {} => result.err[LexAcc, Str]("invalid escaped Unicode scalar"),
    }
}

fn start_unit(ts: List[Token], buf: List[Scalar], high: Option[Int]) -> result.Result[LexAcc, Str] {
    lex_ok(ts, LexMode.InUnicode { buf_rev: buf, left: 4, unit: 0, high: high })
}

fn finish_unit(ts: List[Token], buf: List[Scalar], high: Option[Int], unit: Int) -> result.Result[LexAcc, Str] {
    # Interpret a UTF-16 code unit only after checking for a pair.
    # D800..DBFF and DC00..DFFF each supply ten bits of the scalar.
    let high_start = 55296;
    let low_start = 56320;
    let width = 1024;
    match high {
        Option.Some { value: let hi } when (unit >= low_start, unit < low_start + width) =>
            push_escape_code(65536 + (hi - high_start) * width + (unit - low_start), ts, buf),
        Option.Some { ... } => result.err[LexAcc, Str]("invalid JSON low surrogate"),
        Option.None {} when (unit >= high_start, unit < low_start) =>
            lex_ok(ts, LexMode.NeedLowSlash { buf_rev: buf, high: unit }),
        Option.None {} => push_escape_code(unit, ts, buf),
    }
}

fn step_lex(acc: LexAcc, c: Scalar) -> result.Result[LexAcc, Str] {
    let n = Scalar.to_int(c);
    match acc.mode {
        LexMode.Normal {} => step_normal_scalar(acc.tokens_rev, c),
        LexMode.InString { buf_rev: let buf_rev } =>
            if n == 34 {
                let s = Str.from_scalars(text.reverse[Scalar](buf_rev));
                lex_ok(text.push[Token](Token.Text { value: s }, acc.tokens_rev), LexMode.Normal {})
            } else if n == 92 {
                lex_ok(acc.tokens_rev, LexMode.InEscape { buf_rev: buf_rev })
            } else if n < 32 {
                result.err[LexAcc, Str]("unescaped control character in JSON string")
            } else {
                lex_ok(acc.tokens_rev, LexMode.InString { buf_rev: text.push[Scalar](c, buf_rev) })
            },
        LexMode.InEscape { buf_rev: let buf_rev } =>
            if n == 34 { push_escape_code(34, acc.tokens_rev, buf_rev) }
        else if n == 92 { push_escape_code(92, acc.tokens_rev, buf_rev) }
        else if n == 47 { push_escape_code(47, acc.tokens_rev, buf_rev) }
        else if n == 98 { push_escape_code(8, acc.tokens_rev, buf_rev) }
        else if n == 102 { push_escape_code(12, acc.tokens_rev, buf_rev) }
        else if n == 110 { push_escape_code(10, acc.tokens_rev, buf_rev) }
        else if n == 114 { push_escape_code(13, acc.tokens_rev, buf_rev) }
        else if n == 116 { push_escape_code(9, acc.tokens_rev, buf_rev) }
        else if n == 117 { start_unit(acc.tokens_rev, buf_rev, Option[Int].None {}) }
        else { result.err[LexAcc, Str]("invalid JSON string escape") },
        LexMode.NeedLowSlash { buf_rev: let buf, high: let hi } => {
            if n == 92 { lex_ok(acc.tokens_rev, LexMode.NeedLowU { buf_rev: buf, high: hi }) }
            else { result.err[LexAcc, Str]("missing JSON low surrogate") }
        },
        LexMode.NeedLowU { buf_rev: let buf, high: let hi } => {
            if n == 117 { start_unit(acc.tokens_rev, buf, Option[Int].Some { value: hi }) }
            else { result.err[LexAcc, Str]("missing JSON low surrogate") }
        },
        LexMode.InUnicode { buf_rev: let buf, left: let left, unit: let v, high: let high } =>
            match hex_value(n) {
                Option.None {} => result.err[LexAcc, Str]("invalid \\uXXXX escape in JSON string"),
                Option.Some { value: let digit } => {
                    let next = v * 16 + digit;
                    if left == 1 { finish_unit(acc.tokens_rev, buf, high, next) }
                    else { lex_ok(acc.tokens_rev, LexMode.InUnicode {
                        buf_rev: buf, left: left - 1, unit: next, high: high
                    }) }
                },
            },
        LexMode.InWord { buf_rev: let buf_rev } =>
            if n >= 97, n <= 122 {
                lex_ok(acc.tokens_rev, LexMode.InWord { buf_rev: text.push[Scalar](c, buf_rev) })
            } else {
                result.bind[List[Token], LexAcc, Str, Pure](
                    finish_word(acc.tokens_rev, buf_rev),
                    next => step_normal_scalar(next, c)
                )
            },
        LexMode.InNumber { buf_rev: let buf_rev } =>
            if is_number_cont(n) {
                lex_ok(acc.tokens_rev, LexMode.InNumber { buf_rev: text.push[Scalar](c, buf_rev) })
            } else {
                result.bind[List[Token], LexAcc, Str, Pure](
                    finish_number(acc.tokens_rev, buf_rev),
                    next => step_normal_scalar(next, c)
                )
            },
    }
}

fn lex_tokens(input: Str) -> result.Result[List[Token], Str] {
    result.bind[LexAcc, List[Token], Str, Pure](
        result.try_fold[Scalar, LexAcc, Str, Pure](
            step_lex,
            LexAcc { tokens_rev: [], mode: LexMode.Normal {} },
            Str.scalars(input)
        ),
        acc => {
            let final_rev = match acc.mode {
                LexMode.Normal {} => result.ok[List[Token], Str](acc.tokens_rev),
                LexMode.InString { ... } => result.err[List[Token], Str]("unterminated JSON string"),
                LexMode.InEscape { ... } => result.err[List[Token], Str]("unterminated JSON escape"),
                LexMode.InUnicode { ... } => result.err[List[Token], Str]("unterminated \\uXXXX escape"),
                LexMode.NeedLowSlash { ... } => result.err[List[Token], Str]("missing JSON low surrogate"),
                LexMode.NeedLowU { ... } => result.err[List[Token], Str]("missing JSON low surrogate"),
                LexMode.InWord { buf_rev: let buf_rev } => finish_word(acc.tokens_rev, buf_rev),
                LexMode.InNumber { buf_rev: let buf_rev } => finish_number(acc.tokens_rev, buf_rev),
            };
            result.map[List[Token], List[Token], Str, Pure](final_rev, text.reverse[Token])
        }
    )
}

type Frame {
    cases {
        ArrayStart { pub field items_rev: List[Value]; }
        ArrayAfterComma { pub field items_rev: List[Value]; }
        ArrayAfterVal { pub field items_rev: List[Value]; }
        ObjStart { pub field members_rev: List[Member]; }
        ObjAfterComma { pub field members_rev: List[Member]; }
        ObjAfterKey {
            pub field members_rev: List[Member];
            pub field key: Str;
        }
        ObjExpectVal {
            pub field members_rev: List[Member];
            pub field key: Str;
        }
        ObjAfterVal { pub field members_rev: List[Member]; }
    }
}

type ParseState {
    cases {
        Active { pub field stack: List[Frame]; }
        Done { pub field value: Value; }
    }
}

fn active(stack: List[Frame]) -> result.Result[ParseState, Str] {
    result.ok[ParseState, Str](ParseState.Active { stack: stack })
}

fn attach_value(stack: List[Frame], val: Value) -> result.Result[ParseState, Str] {
    match stack {
        List.Empty {} => result.ok[ParseState, Str](ParseState.Done { value: val }),
        List.Item { value: let top, rest: let rest } => match top {
            Frame.ArrayStart { items_rev: let xs } =>
                active(text.push[Frame](Frame.ArrayAfterVal { items_rev: text.push[Value](val, xs) }, rest)),
            Frame.ArrayAfterComma { items_rev: let xs } =>
                active(text.push[Frame](Frame.ArrayAfterVal { items_rev: text.push[Value](val, xs) }, rest)),
            Frame.ObjExpectVal { members_rev: let ms, key: let key } => active(
                text.push[Frame](
                    Frame.ObjAfterVal { members_rev: text.push[Member](Member { key: key, value: val }, ms) },
                    rest
                )
            ),
            _ => result.err[ParseState, Str]("unexpected JSON value"),
        },
    }
}

fn can_accept_value(stack: List[Frame]) -> Bool {
    match stack {
        List.Empty {} => true,
        List.Item { value: let top, ... } => match top {
            Frame.ArrayStart { ... } => true,
            Frame.ArrayAfterComma { ... } => true,
            Frame.ObjExpectVal { ... } => true,
            _ => false,
        },
    }
}

fn step_parse(state: ParseState, tok: Token) -> result.Result[ParseState, Str] {
    match state {
        ParseState.Done { ... } => result.err[ParseState, Str]("trailing tokens after JSON value"),
        ParseState.Active { stack: let stack } => match tok {
            Token.LBracket {} =>
                if can_accept_value(stack) { active(text.push[Frame](Frame.ArrayStart { items_rev: [] }, stack)) }
            else { result.err[ParseState, Str]("unexpected '[' in JSON") },
            Token.LBrace {} =>
                if can_accept_value(stack) { active(text.push[Frame](Frame.ObjStart { members_rev: [] }, stack)) }
            else { result.err[ParseState, Str]("unexpected '{' in JSON") },
            Token.RBracket {} => match stack {
                List.Item { value: Frame.ArrayStart { items_rev: let xs }, rest: let rest } =>
                    attach_value(rest, Value.Array { items: text.reverse[Value](xs) }),
                List.Item { value: Frame.ArrayAfterVal { items_rev: let xs }, rest: let rest } =>
                    attach_value(rest, Value.Array { items: text.reverse[Value](xs) }),
                _ => result.err[ParseState, Str]("unexpected ']' in JSON"),
            },
            Token.RBrace {} => match stack {
                List.Item { value: Frame.ObjStart { members_rev: let ms }, rest: let rest } =>
                    attach_value(rest, Value.Object { members: text.reverse[Member](ms) }),
                List.Item { value: Frame.ObjAfterVal { members_rev: let ms }, rest: let rest } =>
                    attach_value(rest, Value.Object { members: text.reverse[Member](ms) }),
                _ => result.err[ParseState, Str]("unexpected '}' in JSON"),
            },
            Token.Colon {} => match stack {
                List.Item { value: Frame.ObjAfterKey { members_rev: let ms, key: let key }, rest: let rest } =>
                    active(text.push[Frame](Frame.ObjExpectVal { members_rev: ms, key: key }, rest)),
                _ => result.err[ParseState, Str]("unexpected ':' in JSON"),
            },
            Token.Comma {} => match stack {
                List.Item { value: Frame.ArrayAfterVal { items_rev: let xs }, rest: let rest } =>
                    active(text.push[Frame](Frame.ArrayAfterComma { items_rev: xs }, rest)),
                List.Item { value: Frame.ObjAfterVal { members_rev: let ms }, rest: let rest } =>
                    active(text.push[Frame](Frame.ObjAfterComma { members_rev: ms }, rest)),
                _ => result.err[ParseState, Str]("unexpected ',' in JSON"),
            },
            Token.Text { value: let s } => match stack {
                List.Item { value: Frame.ObjStart { members_rev: let ms }, rest: let rest } =>
                    active(text.push[Frame](Frame.ObjAfterKey { members_rev: ms, key: s }, rest)),
                List.Item { value: Frame.ObjAfterComma { members_rev: let ms }, rest: let rest } =>
                    active(text.push[Frame](Frame.ObjAfterKey { members_rev: ms, key: s }, rest)),
                _ => attach_value(stack, Value.Text { value: s }),
            },
            Token.Null {} => attach_value(stack, Value.Null {}),
            Token.Flag { value: let b } => attach_value(stack, Value.Flag { value: b }),
            Token.Integer { value: let n } => attach_value(stack, Value.Integer { value: n }),
            Token.Decimal { raw: let r } => attach_value(stack, Value.Decimal { raw: r }),
        },
    }
}

## Parses a single RFC 8259 JSON value from `input`.
pub fn parse(input: Str) -> result.Result[Value, Str] {
    result.bind[List[Token], Value, Str, Pure](
        lex_tokens(input),
        tokens => result.bind[ParseState, Value, Str, Pure](
            result.try_fold[Token, ParseState, Str, Pure](step_parse, ParseState.Active { stack: [] }, tokens),
            st => match st {
                ParseState.Done { value: let val } => result.ok[Value, Str](val),
                ParseState.Active { ... } => result.err[Value, Str]("incomplete JSON document"),
            }
        )
    )
}

fn hex_char(d: Int) -> Str {
    if d == 0 { "0" }
    else if d == 1 { "1" }
    else if d == 2 { "2" }
    else if d == 3 { "3" }
    else if d == 4 { "4" }
    else if d == 5 { "5" }
    else if d == 6 { "6" }
    else if d == 7 { "7" }
    else if d == 8 { "8" }
    else if d == 9 { "9" }
    else if d == 10 { "a" }
    else if d == 11 { "b" }
    else if d == 12 { "c" }
    else if d == 13 { "d" }
    else if d == 14 { "e" }
    else { "f" }
}

fn escape_scalar(c: Scalar) -> Str {
    let n = Scalar.to_int(c);
    if n == 34 { "\\\"" }
    else if n == 92 { "\\\\" }
    else if n == 8 { "\\b" }
    else if n == 12 { "\\f" }
    else if n == 10 { "\\n" }
    else if n == 13 { "\\r" }
    else if n == 9 { "\\t" }
    else if n < 32 {
        let base = 16;
        if Int.is_nonzero(base) {
            text.cat3("\\u00", hex_char(n / base), hex_char(n % base))
        } else {
            ""
        }
    } else {
        Str.from_scalars([c])
    }
}

fn quote_str(s: Str) -> Str {
    let parts = List.map[Scalar, Str](escape_scalar, Str.scalars(s));
    text.cat3("\"", text.concat(parts), "\"")
}

fn render_items(xs: List[Value]) -> List[Str] {
    match xs {
        List.Empty {} => [],
        List.Item { value: let v, rest: let tail } =>
            text.push[Str](stringify(v), render_items(tail)),
    }
}

fn render_members(ms: List[Member]) -> List[Str] {
    match ms {
        List.Empty {} => [],
        List.Item { value: Member { key: let k, value: let v }, rest: let tail } =>
            text.push[Str](text.cat3(quote_str(k), ":", stringify(v)), render_members(tail)),
    }
}

## Renders a JSON value into compact UTF-8 text.
pub fn stringify(val: Value) -> Str {
    match val {
        Value.Null {} => "null",
        Value.Flag { value: let b } => if b { "true" } else { "false" },
        Value.Integer { value: let n } => text.int_to_str(n),
        Value.Decimal { raw: let r } => r,
        Value.Text { value: let s } => quote_str(s),
        Value.Array { items: let xs } => text.cat3("[", text.join(",", render_items(xs)), "]"),
        Value.Object { members: let ms } => text.cat3("{", text.join(",", render_members(ms)), "}"),
    }
}

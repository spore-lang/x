## Pure Spore TOML parser producing `json.Value` (tables, dotted keys, arrays, inline tables, multiline strings).

import json;
import result;
import text;

type Tok {
    cases {
        Newline;
        LBracket;
        RBracket;
        LBrace;
        RBrace;
        Comma;
        Dot;
        Eq;
        Text {
            pub field value: Str;
            pub field multi: Bool;
        }
        Word { pub field raw: Str; }
    }
}

fn hex_val(n: Int) -> Option[Int] {
    if n >= 48, n <= 57 { Option[Int].Some { value: n - 48 } }
    else if n >= 97, n <= 102 { Option[Int].Some { value: n - 87 } }
    else if n >= 65, n <= 70 { Option[Int].Some { value: n - 55 } }
    else { Option[Int].None {} }
}

fn is_bare_key_code(n: Int) -> Bool {
    if n >= 97, n <= 122 { true }
    else if n >= 65, n <= 90 { true }
    else if n >= 48, n <= 57 { true }
    else if n == 45 { true }
    else if n == 95 { true }
    else { false }
}

fn is_word_code(n: Int) -> Bool {
    if is_bare_key_code(n) { true }
    else if n == 43 { true }
    else { false }
}

type LexMode {
    cases {
        Normal;
        Comment;
        Word { pub field buf_rev: List[Scalar]; }
        DoubleOpen1;
        DoubleOpen2;
        BasicStr { pub field buf_rev: List[Scalar]; }
        BasicEsc {
            pub field buf_rev: List[Scalar];
            pub field multi: Bool;
        }
        BasicUni {
            pub field buf_rev: List[Scalar];
            pub field hex_rev: List[Int];
            pub field multi: Bool;
        }
        MultiBasic {
            pub field buf_rev: List[Scalar];
            pub field quotes: Int;
            pub field start: Bool;
        }
        SingleOpen1;
        SingleOpen2;
        LiteralStr { pub field buf_rev: List[Scalar]; }
        MultiLiteral {
            pub field buf_rev: List[Scalar];
            pub field quotes: Int;
            pub field start: Bool;
        }
    }
}

type LexAcc {
    pub field toks_rev: List[Tok];
    pub field mode: LexMode;
}

fn l_ok(toks_rev: List[Tok], mode: LexMode) -> result.Result[LexAcc, Str] {
    result.ok[LexAcc, Str](LexAcc { toks_rev: toks_rev, mode: mode })
}

fn emit_quotes(buf_rev: List[Scalar], count: Int, q: Scalar) -> List[Scalar] {
    if count == 1 { text.push[Scalar](q, buf_rev) }
    else if count == 2 { text.push[Scalar](q, text.push[Scalar](q, buf_rev)) }
    else { buf_rev }
}

fn push_esc(code: Int, toks_rev: List[Tok], buf_rev: List[Scalar], multi: Bool) -> result.Result[LexAcc, Str] {
    match Scalar.try_from_int(code) {
        Option.None {} => result.err[LexAcc, Str]("invalid escaped Unicode scalar in TOML"),
        Option.Some { value: let sc } => {
            let next_buf = text.push[Scalar](sc, buf_rev);
            let next_mode = if multi {
                LexMode.MultiBasic { buf_rev: next_buf, quotes: 0, start: false }
            } else {
                LexMode.BasicStr { buf_rev: next_buf }
            };
            l_ok(toks_rev, next_mode)
        },
    }
}

fn step_normal(toks_rev: List[Tok], c: Scalar) -> result.Result[LexAcc, Str] {
    let n = Scalar.to_int(c);
    let push_t = (t: Tok) => l_ok(text.push[Tok](t, toks_rev), LexMode.Normal {});
    if n == 32 { l_ok(toks_rev, LexMode.Normal {}) }
    else if n == 9 { l_ok(toks_rev, LexMode.Normal {}) }
    else if n == 13 { l_ok(toks_rev, LexMode.Normal {}) }
    else if n == 10 { push_t(Tok.Newline {}) }
    else if n == 35 { l_ok(toks_rev, LexMode.Comment {}) }
    else if n == 91 { push_t(Tok.LBracket {}) }
    else if n == 93 { push_t(Tok.RBracket {}) }
    else if n == 123 { push_t(Tok.LBrace {}) }
    else if n == 125 { push_t(Tok.RBrace {}) }
    else if n == 44 { push_t(Tok.Comma {}) }
    else if n == 46 { push_t(Tok.Dot {}) }
    else if n == 61 { push_t(Tok.Eq {}) }
    else if n == 34 { l_ok(toks_rev, LexMode.DoubleOpen1 {}) }
    else if n == 39 { l_ok(toks_rev, LexMode.SingleOpen1 {}) }
    else if is_word_code(n) { l_ok(toks_rev, LexMode.Word { buf_rev: [c] }) }
    else { result.err[LexAcc, Str]("unexpected character in TOML") }
}

fn step_toml_lex(acc: LexAcc, c: Scalar) -> result.Result[LexAcc, Str] {
    let n = Scalar.to_int(c);
    let toks = acc.toks_rev;
    match acc.mode {
        LexMode.Normal {} => step_normal(toks, c),
        LexMode.Comment {} =>
            if n == 10 { l_ok(text.push[Tok](Tok.Newline {}, toks), LexMode.Normal {}) }
        else { l_ok(toks, LexMode.Comment {}) },
        LexMode.Word { buf_rev: let buf } =>
            if is_word_code(n) {
                l_ok(toks, LexMode.Word { buf_rev: text.push[Scalar](c, buf) })
            } else {
                let word = Tok.Word { raw: Str.from_scalars(text.reverse[Scalar](buf)) };
                step_normal(text.push[Tok](word, toks), c)
            },
        LexMode.DoubleOpen1 {} =>
            if n == 34 { l_ok(toks, LexMode.DoubleOpen2 {}) }
        else if n == 92 { l_ok(toks, LexMode.BasicEsc { buf_rev: [], multi: false }) }
        else if n == 10 { result.err[LexAcc, Str]("unterminated TOML basic string") }
        else { l_ok(toks, LexMode.BasicStr { buf_rev: [c] }) },
        LexMode.DoubleOpen2 {} =>
            if n == 34 { l_ok(toks, LexMode.MultiBasic { buf_rev: [], quotes: 0, start: true }) }
        else { step_normal(text.push[Tok](Tok.Text { value: "", multi: false }, toks), c) },
        LexMode.BasicStr { buf_rev: let buf } =>
            if n == 34 {
                let s = Str.from_scalars(text.reverse[Scalar](buf));
                l_ok(text.push[Tok](Tok.Text { value: s, multi: false }, toks), LexMode.Normal {})
            } else if n == 92 {
                l_ok(toks, LexMode.BasicEsc { buf_rev: buf, multi: false })
            } else if n == 10 {
                result.err[LexAcc, Str]("unterminated TOML basic string")
            } else {
                l_ok(toks, LexMode.BasicStr { buf_rev: text.push[Scalar](c, buf) })
            },
        LexMode.BasicEsc { buf_rev: let buf, multi: let multi } =>
            if n == 34 { push_esc(34, toks, buf, multi) }
        else if n == 92 { push_esc(92, toks, buf, multi) }
        else if n == 98 { push_esc(8, toks, buf, multi) }
        else if n == 102 { push_esc(12, toks, buf, multi) }
        else if n == 110 { push_esc(10, toks, buf, multi) }
        else if n == 114 { push_esc(13, toks, buf, multi) }
        else if n == 116 { push_esc(9, toks, buf, multi) }
        else if n == 117 { l_ok(toks, LexMode.BasicUni { buf_rev: buf, hex_rev: [], multi: multi }) }
        else { result.err[LexAcc, Str]("invalid escape in TOML string") },
        LexMode.BasicUni { buf_rev: let buf, hex_rev: let hx, multi: let multi } =>
            match hex_val(n) {
                Option.None {} => result.err[LexAcc, Str]("invalid \\uXXXX escape in TOML"),
                Option.Some { value: let d } => {
                    let next_hx = text.push[Int](d, hx);
                    match next_hx {
                        List.Item {
                            value: let d4,
                            rest: List.Item {
                                value: let d3,
                                rest: List.Item {
                                    value: let d2,
                                    rest: List.Item { value: let d1, rest: List.Empty {} },
                                },
                            },
                        } => push_esc(d1 * 4096 + d2 * 256 + d3 * 16 + d4, toks, buf, multi),
                        _ => l_ok(toks, LexMode.BasicUni { buf_rev: buf, hex_rev: next_hx, multi: multi }),
                    }
                },
            },
        LexMode.MultiBasic { buf_rev: let buf, quotes: let q, start: let start } =>
            if text.both(start, n == 13) {
                l_ok(toks, LexMode.MultiBasic { buf_rev: buf, quotes: 0, start: true })
            } else if text.both(start, n == 10) {
                l_ok(toks, LexMode.MultiBasic { buf_rev: buf, quotes: 0, start: false })
            } else if n == 34 {
                if q == 2 {
                    let s = Str.from_scalars(text.reverse[Scalar](buf));
                    l_ok(text.push[Tok](Tok.Text { value: s, multi: true }, toks), LexMode.Normal {})
                } else {
                    l_ok(toks, LexMode.MultiBasic { buf_rev: buf, quotes: q + 1, start: false })
                }
            } else if n == 92 {
                let flushed = match Scalar.try_from_int(34) {
                    Option.Some { value: let dq } => emit_quotes(buf, q, dq),
                    Option.None {} => buf,
                };
                l_ok(toks, LexMode.BasicEsc { buf_rev: flushed, multi: true })
            } else if n == 13 {
                l_ok(toks, LexMode.MultiBasic { buf_rev: buf, quotes: q, start: false })
            } else {
                let flushed = match Scalar.try_from_int(34) {
                    Option.Some { value: let dq } => emit_quotes(buf, q, dq),
                    Option.None {} => buf,
                };
                l_ok(toks, LexMode.MultiBasic { buf_rev: text.push[Scalar](c, flushed), quotes: 0, start: false })
            },
        LexMode.SingleOpen1 {} =>
            if n == 39 { l_ok(toks, LexMode.SingleOpen2 {}) }
        else if n == 10 { result.err[LexAcc, Str]("unterminated TOML literal string") }
        else { l_ok(toks, LexMode.LiteralStr { buf_rev: [c] }) },
        LexMode.SingleOpen2 {} =>
            if n == 39 { l_ok(toks, LexMode.MultiLiteral { buf_rev: [], quotes: 0, start: true }) }
        else { step_normal(text.push[Tok](Tok.Text { value: "", multi: false }, toks), c) },
        LexMode.LiteralStr { buf_rev: let buf } =>
            if n == 39 {
                let s = Str.from_scalars(text.reverse[Scalar](buf));
                l_ok(text.push[Tok](Tok.Text { value: s, multi: false }, toks), LexMode.Normal {})
            } else if n == 10 {
                result.err[LexAcc, Str]("unterminated TOML literal string")
            } else {
                l_ok(toks, LexMode.LiteralStr { buf_rev: text.push[Scalar](c, buf) })
            },
        LexMode.MultiLiteral { buf_rev: let buf, quotes: let q, start: let start } =>
            if text.both(start, n == 13) {
                l_ok(toks, LexMode.MultiLiteral { buf_rev: buf, quotes: 0, start: true })
            } else if text.both(start, n == 10) {
                l_ok(toks, LexMode.MultiLiteral { buf_rev: buf, quotes: 0, start: false })
            } else if n == 39 {
                if q == 2 {
                    let s = Str.from_scalars(text.reverse[Scalar](buf));
                    l_ok(text.push[Tok](Tok.Text { value: s, multi: true }, toks), LexMode.Normal {})
                } else {
                    l_ok(toks, LexMode.MultiLiteral { buf_rev: buf, quotes: q + 1, start: false })
                }
            } else if n == 13 {
                l_ok(toks, LexMode.MultiLiteral { buf_rev: buf, quotes: q, start: false })
            } else {
                let flushed = match Scalar.try_from_int(39) {
                    Option.Some { value: let sq } => emit_quotes(buf, q, sq),
                    Option.None {} => buf,
                };
                l_ok(toks, LexMode.MultiLiteral { buf_rev: text.push[Scalar](c, flushed), quotes: 0, start: false })
            },
    }
}

fn lex_toml(input: Str) -> result.Result[List[Tok], Str] {
    result.bind[LexAcc, List[Tok], Str, Pure](
        result.try_fold[Scalar, LexAcc, Str, Pure](
            step_toml_lex,
            LexAcc { toks_rev: [], mode: LexMode.Normal {} },
            Str.scalars(input)
        ),
        acc => {
            let final_rev = match acc.mode {
                LexMode.Normal {} => result.ok[List[Tok], Str](acc.toks_rev),
                LexMode.Comment {} => result.ok[List[Tok], Str](acc.toks_rev),
                LexMode.DoubleOpen2 {} => result.ok[List[Tok], Str](text.push[Tok](Tok.Text { value: "", multi: false }, acc.toks_rev)),
                LexMode.SingleOpen2 {} => result.ok[List[Tok], Str](text.push[Tok](Tok.Text { value: "", multi: false }, acc.toks_rev)),
                LexMode.Word { buf_rev: let buf } =>
                    result.ok[List[Tok], Str](text.push[Tok](Tok.Word { raw: Str.from_scalars(text.reverse[Scalar](buf)) }, acc.toks_rev)),
                _ => result.err[List[Tok], Str]("unterminated TOML string"),
            };
            result.map[List[Tok], List[Tok], Str, Pure](final_rev, text.reverse[Tok])
        }
    )
}

type Tree {
    cases {
        Atom { pub field tok: Tok; }
        Group {
            pub field open: Int;
            pub field items: List[Tree];
        }
    }
}

type GroupFrame {
    pub field open: Int;
    pub field items_rev: List[Tree];
}

type GroupAcc {
    pub field top_rev: List[Tree];
    pub field stack: List[GroupFrame];
}

fn push_tree(acc: GroupAcc, item: Tree) -> GroupAcc {
    match acc.stack {
        List.Empty {} => GroupAcc { top_rev: text.push[Tree](item, acc.top_rev), stack: [] },
        List.Item { value: let f, rest: let rest } => GroupAcc {
            top_rev: acc.top_rev,
            stack: text.push[GroupFrame](GroupFrame { open: f.open, items_rev: text.push[Tree](item, f.items_rev) }, rest),
        },
    }
}

fn step_group(acc: GroupAcc, tok: Tok) -> result.Result[GroupAcc, Str] {
    match tok {
        Tok.LBracket {} => result.ok[GroupAcc, Str](GroupAcc {
            top_rev: acc.top_rev,
            stack: text.push[GroupFrame](GroupFrame { open: 91, items_rev: [] }, acc.stack),
        }),
        Tok.LBrace {} => result.ok[GroupAcc, Str](GroupAcc {
            top_rev: acc.top_rev,
            stack: text.push[GroupFrame](GroupFrame { open: 123, items_rev: [] }, acc.stack),
        }),
        Tok.RBracket {} => match acc.stack {
            List.Item { value: let f, rest: let rest } =>
                if f.open == 91 {
                    let grp = Tree.Group { open: 91, items: text.reverse[Tree](f.items_rev) };
                    result.ok[GroupAcc, Str](push_tree(GroupAcc { top_rev: acc.top_rev, stack: rest }, grp))
                } else {
                    result.err[GroupAcc, Str]("mismatched ']' in TOML")
                },
            List.Empty {} => result.err[GroupAcc, Str]("unexpected ']' in TOML"),
        },
        Tok.RBrace {} => match acc.stack {
            List.Item { value: let f, rest: let rest } =>
                if f.open == 123 {
                    let grp = Tree.Group { open: 123, items: text.reverse[Tree](f.items_rev) };
                    result.ok[GroupAcc, Str](push_tree(GroupAcc { top_rev: acc.top_rev, stack: rest }, grp))
                } else {
                    result.err[GroupAcc, Str]("mismatched '}' in TOML")
                },
            List.Empty {} => result.err[GroupAcc, Str]("unexpected '}' in TOML"),
        },
        _ => result.ok[GroupAcc, Str](push_tree(acc, Tree.Atom { tok: tok })),
    }
}

fn group_tokens(toks: List[Tok]) -> result.Result[List[Tree], Str] {
    result.bind[GroupAcc, List[Tree], Str, Pure](
        result.try_fold[Tok, GroupAcc, Str, Pure](step_group, GroupAcc { top_rev: [], stack: [] }, toks),
        acc => if text.is_empty[GroupFrame](acc.stack) {
            result.ok[List[Tree], Str](text.reverse[Tree](acc.top_rev))
        } else {
            result.err[List[Tree], Str]("unclosed '[' or '{' in TOML")
        }
    )
}

fn parse_toml_int_digits(xs: List[Scalar], prev_under: Bool, digits_rev: List[Scalar]) -> Option[Str] {
    match xs {
        List.Empty {} =>
            if text.either(prev_under, text.is_empty[Scalar](digits_rev)) {
                Option[Str].None {}
            } else {
                Option[Str].Some { value: Str.from_scalars(text.reverse[Scalar](digits_rev)) }
            },
        List.Item { value: let c, rest: let tail } => {
            let n = Scalar.to_int(c);
            if text.is_digit_code(n) {
                parse_toml_int_digits(tail, false, text.push[Scalar](c, digits_rev))
            } else if n == 95 {
                if text.either(prev_under, text.is_empty[Scalar](digits_rev)) {
                    Option[Str].None {}
                } else {
                    parse_toml_int_digits(tail, true, digits_rev)
                }
            } else {
                Option[Str].None {}
            }
        },
    }
}

fn parse_toml_int(raw: Str) -> Option[Int] {
    let pair = match text.strip_prefix(raw, "+") {
        Option.Some { value: let rest } => (false, rest),
        Option.None {} => match text.strip_prefix(raw, "-") {
            Option.Some { value: let rest } => (true, rest),
            Option.None {} => (false, raw),
        },
    };
    match parse_toml_int_digits(Str.scalars(pair.1), false, []) {
        Option.None {} => Option[Int].None {},
        Option.Some { value: let clean } =>
            if text.both(text.not(clean == "0"), text.starts_with(clean, "0")) {
                Option[Int].None {}
            } else {
                match text.parse_nonneg_int(clean) {
                    Option.None {} => Option[Int].None {},
                    Option.Some { value: let n } =>
                        Option[Int].Some { value: if pair.0 { 0 - n } else { n } },
                }
            },
    }
}

fn parse_key_tree(tree: Tree) -> result.Result[Str, Str] {
    match tree {
        Tree.Atom { tok: Tok.Text { value: let s, multi: Bool.False {} } } => result.ok[Str, Str](s),
        Tree.Atom { tok: Tok.Word { raw: let s } } =>
            if text.all[Scalar](Str.scalars(s), c => is_bare_key_code(Scalar.to_int(c))) {
                result.ok[Str, Str](s)
            } else {
                result.err[Str, Str](text.cat2("invalid TOML bare key: ", s))
            },
        _ => result.err[Str, Str]("expected TOML key"),
    }
}

fn parse_array_items(xs: List[Tree], rev: List[json.Value], need_comma: Bool) -> result.Result[json.Value, Str] {
    match xs {
        List.Empty {} => result.ok[json.Value, Str](json.Value.Array { items: text.reverse[json.Value](rev) }),
        List.Item { value: let item, rest: let tail } => match item {
            Tree.Atom { tok: Tok.Newline {} } => parse_array_items(tail, rev, need_comma),
            Tree.Atom { tok: Tok.Comma {} } =>
                if need_comma { parse_array_items(tail, rev, false) }
            else { result.err[json.Value, Str]("unexpected comma in TOML array") },
            _ =>
                if need_comma {
                    result.err[json.Value, Str]("expected comma in TOML array")
                } else {
                    match parse_value(item) {
                        result.Result.Err { error: let e } => result.err[json.Value, Str](e),
                        result.Result.Ok { value: let v } =>
                            parse_array_items(tail, text.push[json.Value](v, rev), true),
                    }
                },
        },
    }
}

fn has_member(ms: List[json.Member], key: Str) -> Bool {
    text.any[json.Member](ms, m => m.key == key)
}

fn parse_inline_table(xs: List[Tree], rev: List[json.Member]) -> result.Result[json.Value, Str] {
    match xs {
        List.Empty {} => result.ok[json.Value, Str](json.Value.Object { members: text.reverse[json.Member](rev) }),
        List.Item { value: let k_tree, rest: let tail } => match parse_key_tree(k_tree) {
            result.Result.Err { error: let e } => result.err[json.Value, Str](e),
            result.Result.Ok { value: let key } =>
                if has_member(rev, key) {
                    result.err[json.Value, Str](text.cat2("duplicate key in inline table: ", key))
                } else {
                    match tail {
                        List.Item {
                            value: Tree.Atom { tok: Tok.Eq {} },
                            rest: List.Item { value: let v_tree, rest: let more },
                        } => match parse_value(v_tree) {
                            result.Result.Err { error: let e } => result.err[json.Value, Str](e),
                            result.Result.Ok { value: let val } => {
                                let next_rev = text.push[json.Member](json.Member { key: key, value: val }, rev);
                                match more {
                                    List.Empty {} =>
                                        result.ok[json.Value, Str](json.Value.Object { members: text.reverse[json.Member](next_rev) }),
                                    List.Item { value: Tree.Atom { tok: Tok.Comma {} }, rest: let rest } =>
                                        if List.Item { ... } = rest {
                                            parse_inline_table(rest, next_rev)
                                        } else {
                                            result.err[json.Value, Str]("expected key after ',' in inline table")
                                        },
                                    _ => result.err[json.Value, Str]("expected ',' and next key in inline table"),
                                }
                            },
                        },
                        _ => result.err[json.Value, Str]("expected '=' and value in inline table"),
                    }
                },
        },
    }
}

fn parse_value(tree: Tree) -> result.Result[json.Value, Str] {
    match tree {
        Tree.Atom { tok: Tok.Text { value: let s, ... } } => result.ok[json.Value, Str](json.Value.Text { value: s }),
        Tree.Atom { tok: Tok.Word { raw: let raw } } =>
            if raw == "true" { result.ok[json.Value, Str](json.Value.Flag { value: true }) }
        else if raw == "false" { result.ok[json.Value, Str](json.Value.Flag { value: false }) }
        else {
            match parse_toml_int(raw) {
                Option.Some { value: let n } => result.ok[json.Value, Str](json.Value.Integer { value: n }),
                Option.None {} => result.err[json.Value, Str](text.cat2("unsupported TOML value: ", raw)),
            }
        },
        Tree.Group { open: 91, items: let xs } => parse_array_items(xs, [], false),
        Tree.Group { open: 123, items: let xs } => parse_inline_table(xs, []),
        _ => result.err[json.Value, Str]("expected TOML value"),
    }
}

type Origin {
    cases {
        Implicit;
        Header;
        Dotted;
    }
}

type Node {
    cases {
        Fixed { pub field item: json.Value; }
        Table {
            pub field origin: Origin;
            pub field fields: List[NodeEntry];
        }
        Rows {
            pub field current: List[NodeEntry];
            pub field earlier: List[json.Value];
        }
    }
}

type NodeEntry {
    pub field key: Str;
    pub field node: Node;
}

type KeyStep {
    pub field name: Str;
    pub field dotted: Bool;
}

type Action {
    cases {
        Assign { pub field item: json.Value; }
        Table;
        Row;
    }
}

type DocState {
    pub field root: List[NodeEntry];
    pub field scope: List[KeyStep];
}

fn get_entry(xs: List[NodeEntry], key: Str) -> Option[Node] {
    List.fold_left[NodeEntry, Option[Node]](
        (found, e) => if e.key == key { Option[Node].Some { value: e.node } } else { found },
        Option[Node].None {},
        xs
    )
}

fn set_entry(xs: List[NodeEntry], key: Str, node: Node) -> List[NodeEntry] {
    match xs {
        List.Empty {} => [NodeEntry { key: key, node: node }],
        List.Item { value: let e, rest: let tail } =>
            if e.key == key {
                text.push[NodeEntry](NodeEntry { key: key, node: node }, tail)
            } else {
                text.push[NodeEntry](e, set_entry(tail, key, node))
            },
    }
}

fn freeze_members(xs: List[NodeEntry]) -> List[json.Member] {
    match xs {
        List.Empty {} => [],
        List.Item { value: NodeEntry { key: let name, node: let node }, rest: let tail } => {
            let v = match node {
                Node.Fixed { item: let item } => item,
                Node.Table { fields: let fs, ... } => json.Value.Object { members: freeze_members(fs) },
                Node.Rows { current: let row, earlier: let earlier } => json.Value.Array {
                    items: text.reverse[json.Value](
                        text.push[json.Value](json.Value.Object { members: freeze_members(row) }, earlier)
                    ),
                },
            };
            text.push[json.Member](json.Member { key: name, value: v }, freeze_members(tail))
        },
    }
}

fn define_leaf(old: Option[Node], op: Action) -> result.Result[Node, Str] {
    match old {
        Option.None {} => result.ok[Node, Str](match op {
            Action.Assign { item: let v } => Node.Fixed { item: v },
            Action.Table {} => Node.Table { origin: Origin.Header {}, fields: [] },
            Action.Row {} => Node.Rows { current: [], earlier: [] },
        }),
        Option.Some { value: let node } => match (node, op) {
            (Node.Table { origin: Origin.Implicit {}, fields: let fs }, Action.Table {}) =>
                result.ok[Node, Str](Node.Table { origin: Origin.Header {}, fields: fs }),
            (Node.Rows { current: let row, earlier: let earlier }, Action.Row {}) =>
                result.ok[Node, Str](Node.Rows {
                    current: [],
                    earlier: text.push[json.Value](json.Value.Object { members: freeze_members(row) }, earlier),
                }),
            _ => result.err[Node, Str]("duplicate TOML key or conflicting table"),
        },
    }
}

fn put_path(fields: List[NodeEntry], path: List[KeyStep], op: Action) -> result.Result[List[NodeEntry], Str] {
    match path {
        List.Empty {} => result.err[List[NodeEntry], Str]("empty TOML key path"),
        List.Item { value: let k, rest: let tail } => {
            let old = get_entry(fields, k.name);
            let child = match tail {
                List.Empty {} => define_leaf(old, op),
                _ => {
                    let base = match old {
                        Option.None {} => Node.Table { origin: Origin.Implicit {}, fields: [] },
                        Option.Some { value: let n } => n,
                    };
                    match base {
                        Node.Table { origin: let origin, fields: let sub } =>
                            if k.dotted, Origin.Header {} = origin {
                                result.err[Node, Str]("TOML table already defined")
                            } else {
                                result.map[List[NodeEntry], Node, Str, Pure](
                                    put_path(sub, tail, op),
                                    next => Node.Table {
                                        origin: if k.dotted { Origin.Dotted {} } else { origin },
                                        fields: next,
                                    }
                                )
                            },
                        Node.Rows { current: let row, earlier: let earlier } =>
                            if k.dotted {
                                result.err[Node, Str]("cannot extend TOML array by dotted key")
                            } else {
                                result.map[List[NodeEntry], Node, Str, Pure](
                                    put_path(row, tail, op),
                                    next => Node.Rows { current: next, earlier: earlier }
                                )
                            },
                        Node.Fixed { ... } => result.err[Node, Str]("TOML key is not an open table"),
                    }
                },
            };
            result.map[Node, List[NodeEntry], Str, Pure](child, node => set_entry(fields, k.name, node))
        },
    }
}

type LineKind {
    cases {
        Pair;
        Header;
        Row;
    }
}

fn apply_action(doc: DocState, rev_keys: List[KeyStep], op: Action) -> result.Result[DocState, Str] {
    let keys = text.reverse[KeyStep](rev_keys);
    let full_path = match op {
        Action.Assign { ... } => List.append[KeyStep](doc.scope, keys),
        _ => keys,
    };
    result.map[List[NodeEntry], DocState, Str, Pure](
        put_path(doc.root, full_path, op),
        next_root => DocState {
            root: next_root,
            scope: match op {
                Action.Assign { ... } => doc.scope,
                _ => keys,
            },
        }
    )
}

fn parse_keys(xs: List[Tree], rev: List[KeyStep], kind: LineKind, doc: DocState) -> result.Result[DocState, Str] {
    match xs {
        List.Empty {} => result.err[DocState, Str]("expected TOML key"),
        List.Item { value: let first, rest: let tail } => match parse_key_tree(first) {
            result.Result.Err { error: let e } => result.err[DocState, Str](e),
            result.Result.Ok { value: let name } => {
                let step = KeyStep { name: name, dotted: match kind { LineKind.Pair {} => true, _ => false } };
                let next_rev = text.push[KeyStep](step, rev);
                match tail {
                    List.Empty {} => match kind {
                        LineKind.Pair {} => result.err[DocState, Str]("expected '=' in TOML assignment"),
                        LineKind.Header {} => apply_action(doc, next_rev, Action.Table {}),
                        LineKind.Row {} => apply_action(doc, next_rev, Action.Row {}),
                    },
                    List.Item { value: Tree.Atom { tok: Tok.Dot {} }, rest: let rest } =>
                        parse_keys(rest, next_rev, kind, doc),
                    List.Item {
                        value: Tree.Atom { tok: Tok.Eq {} },
                        rest: List.Item { value: let v_tree, rest: List.Empty {} },
                    } => match kind {
                        LineKind.Pair {} => result.bind[json.Value, DocState, Str, Pure](
                            parse_value(v_tree),
                            val => apply_action(doc, next_rev, Action.Assign { item: val })
                        ),
                        _ => result.err[DocState, Str]("unexpected '=' in TOML header"),
                    },
                    _ => result.err[DocState, Str]("unexpected trailing tokens in TOML line"),
                }
            },
        },
    }
}

fn eval_statement(line: List[Tree], doc: DocState) -> result.Result[DocState, Str] {
    match line {
        List.Empty {} => result.ok[DocState, Str](doc),
        List.Item { value: Tree.Group { open: 91, items: let items }, rest: List.Empty {} } =>
            match items {
                List.Item { value: Tree.Group { open: 91, items: let path }, rest: List.Empty {} } =>
                    parse_keys(path, [], LineKind.Row {}, doc),
                _ => parse_keys(items, [], LineKind.Header {}, doc),
            },
        _ => parse_keys(line, [], LineKind.Pair {}, doc),
    }
}

fn eval_lines(trees: List[Tree], line_rev: List[Tree], doc: DocState) -> result.Result[DocState, Str] {
    match trees {
        List.Empty {} => eval_statement(text.reverse[Tree](line_rev), doc),
        List.Item { value: Tree.Atom { tok: Tok.Newline {} }, rest: let tail } =>
            match eval_statement(text.reverse[Tree](line_rev), doc) {
                result.Result.Err { error: let e } => result.err[DocState, Str](e),
                result.Result.Ok { value: let next } => eval_lines(tail, [], next),
            },
        List.Item { value: let item, rest: let tail } =>
            eval_lines(tail, text.push[Tree](item, line_rev), doc),
    }
}

## Parses a TOML configuration document into a `json.Value.Object`.
pub fn parse(input: Str) -> result.Result[json.Value, Str] {
    result.bind[List[Tok], json.Value, Str, Pure](
        lex_toml(input),
        toks => result.bind[List[Tree], json.Value, Str, Pure](
            group_tokens(toks),
            trees => result.map[DocState, json.Value, Str, Pure](
                eval_lines(trees, [], DocState { root: [], scope: [] }),
                doc => json.Value.Object { members: freeze_members(doc.root) }
            )
        )
    )
}

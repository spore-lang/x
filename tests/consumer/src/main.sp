## Consumer verification suite covering every public module of `spore-lang/x`.

import cli;
import frontmatter;
import json;
import list;
import markdown;
import os;
import result;
import text;
import toml;
import utf8;

infixr:30 ">>" = Id.compose;

fn three_chunks(s: utf8.Decoder, a: List[os.Byte], b: List[os.Byte], c: List[os.Byte]) -> (
    utf8.feed(s, List.append(List.append(a, b), c)) ~= utf8.feed(utf8.feed(utf8.feed(s, a), b), c)
) {
    Id.map(xs => utf8.feed(s, xs), list.append_assoc(a, b, c)) >>
        utf8.chunks(s, a, List.append(b, c)) >> utf8.chunks(utf8.feed(s, a), b, c)
}

fn erase_last[A: Type](xs: List[A], x: A) -> (list.erase(list.at(xs, x, [])) ~= xs) {
    list.append_empty(xs)
}

fn erase_later[A: Type, xs: List[A], x: A](y: A, h: list.Member[A, xs, x]) -> (
    list.erase(list.later(y, h)) ~= List[A].Item { value: y, rest: list.erase(h) }
) {
    refl(List[A].Item { value: y, rest: list.erase(h) })
}

fn lookup_second[A: Type](x: A) -> (
    list.All.get(list.All.build([x, x], y => list.Member[A, [x, x], y], (_, h) => h), list.at([x], x, [])) ~=
        list.at([x], x, [])
) {
    refl(list.at([x], x, []))
}

fn no_position[A: Type, x: A](h: list.Member[A, [], x]) -> Empty {
    list.All.get(list.All.empty[A](_ => Empty), h)
}

fn test_list_occurrences() -> Bool {
    let xs = ["intro", "loop", "intro", "end"];
    let first = list.here("intro", ["loop", "intro", "end"]);
    let second = list.at(["intro", "loop"], "intro", ["end"]);
    let offsets = list.All.build(xs, _ => Int, (_, h) => List.length(h.before));
    if list.All.get(offsets, first) == 0,
    list.All.get(offsets, second) == 2,
    text.str_list_eq(list.erase(first), ["loop", "intro", "end"]) {
        text.str_list_eq(list.erase(second), ["intro", "loop", "end"])
    } else {
        false
    }
}

fn test_list_dependent_evidence() -> Bool {
    let xs = [true, false, true];
    let positions = list.All.build(xs, x => list.Member[Bool, xs, x], (_, h) => h);
    let last = list.later(true, list.later(false, list.here(true, [])));
    let selected = list.All.get(positions, last);
    text.both(List.length(selected.before) == 2, List.length(selected.after) == 0)
}

fn test_result_combinators() -> Bool {
    let doubled = result.map[Int, Int, Str, Pure](result.ok[Int, Str](21), x => x * 2);
    let sum_ok = result.try_fold[Int, Int, Str, Pure](
        (acc, x) => if x < 0 { result.err[Int, Str]("neg") } else { result.ok[Int, Str](acc + x) },
        0,
        [1, 2, 3, 4]
    );
    let sum_err = result.try_fold[Int, Int, Str, Pure](
        (acc, x) => if x < 0 { result.err[Int, Str]("neg") } else { result.ok[Int, Str](acc + x) },
        0,
        [1, -2, 3]
    );
    if result.unwrap_or[Int, Str](doubled, 0) == 42,
    result.unwrap_or[Int, Str](sum_ok, 0) == 10,
    result.is_err[Int, Str](sum_err) {
        true
    } else {
        false
    }
}

fn test_text_operations() -> Bool {
    let sorted = text.sort_strs(["c", "a", "b"]);
    let parsed_ok = match text.parse_nonneg_int("4096") {
        Option.Some { value: let n } => n == 4096,
        Option.None {} => false,
    };
    if text.trim("  hello world \t\r ") == "hello world",
    text.strip_quotes("'\"spore\"'") == "spore",
    text.starts_with("https://example.com", "https://"),
    text.ends_with("docs/guide.md", ".md"),
    text.not(text.contains("abc def", "cd")),
    text.int_to_str(-42) == "-42",
    text.file_stem("skills/spore/SKILL.md") == "SKILL",
    text.str_list_eq(sorted, ["a", "b", "c"]),
    parsed_ok {
        true
    } else {
        false
    }
}

fn test_utf8_streaming_and_rejections() -> Bool {
    let part1 = utf8.feed(utf8.initial, [65u8, 240u8, 159u8]);
    let part2 = utf8.feed(utf8.feed(part1, []), [152u8]);
    let ok_emoji = match utf8.finish(utf8.feed(part2, [128u8])) {
        result.Result.Ok { value: let s } => s == "A😀",
        result.Result.Err { ... } => false,
    };
    let bad_overlong = match utf8.decode([192u8, 128u8]) {
        result.Result.Err { error: let e } => text.both(e.span.start == 0, e.span.end == 1),
        result.Result.Ok { ... } => false,
    };
    let bad_surrogate = result.is_err[Str, utf8.DecodeError](utf8.decode([237u8, 160u8, 128u8]));
    let bad_trunc = match utf8.finish(part2) {
        result.Result.Err { error: let e } => text.both(e.span.start == 1, e.span.end == 4),
        result.Result.Ok { ... } => false,
    };
    if ok_emoji, bad_overlong, bad_surrogate, bad_trunc { true } else { false }
}

fn test_json_parse_and_stringify() -> Bool {
    let sample = "{\"ok\":true,\"items\":[\"a\\nb\",null,42],\"nested\":{\"k\":\"v\"}}";
    let round_trip = match json.parse(sample) {
        result.Result.Ok { value: let v } => json.stringify(v) == sample,
        result.Result.Err { ... } => false,
    };
    let is_err = (s: Str) => result.is_err[json.Value, Str](json.parse(s));
    if round_trip, is_err("[1,2,]"), is_err("{} {}"), is_err("01") { true } else { false }
}

fn test_toml_manifest_and_errors() -> Bool {
    let sample = """
    format = +1_000
    [package]
    name = "x"
    tags = ["a", # comment
        "b",]
    [deps]
    info = { path = '../text', visible = true }
    [[entry]]
    name = '''
    first
    line'''
    [[entry]]
    name = "second"
    """;
    let expected = "{\"format\":1000,\"package\":{\"name\":\"x\",\"tags\":[\"a\",\"b\"]},\"deps\":{\"info\":{\"path\":\"../text\",\"visible\":true}},\"entry\":[{\"name\":\"first\\nline\"},{\"name\":\"second\"}]}";
    let ok_parse = match toml.parse(sample) {
        result.Result.Ok { value: let v } => json.stringify(v) == expected,
        result.Result.Err { ... } => false,
    };
    let dup_err = result.is_err[json.Value, Str](toml.parse("[a]\nx = 1\nx = 2\n"));
    let conflict_err = result.is_err[json.Value, Str](toml.parse("a = 1\n[a]\n"));
    let leading_zero_err = result.is_err[json.Value, Str](toml.parse("x = 01\n"));
    if ok_parse, dup_err, conflict_err, leading_zero_err { true } else { false }
}

fn test_frontmatter_and_markdown() -> Bool {
    let doc = """
    ---
    # comment
    name: x-demo
    description: >-
      Incubation package
      for Spore.
    ---
    # Spore Formal Contract (`spore-verify`)
    ## [Linked](https://example.com) Section
    ## Repeated
    ## Repeated
    See [guide](refs/a.md#intro) and ![img](pic.png) and `[inline](skip.md)`.
    ```spore
    fn id(x: Int) -> Int { x }
    ```
    """;
    let fm_ok = match frontmatter.parse(doc) {
        result.Result.Ok { value: let es } => text.both(
            frontmatter.lookup(es, "name") == "x-demo",
            frontmatter.lookup(es, "description") == "Incubation package for Spore."
        ),
        result.Result.Err { ... } => false,
    };
    let fm_err = text.both(
        result.is_err[List[frontmatter.Entry], Str](frontmatter.parse("# no frontmatter\n")),
        result.is_err[List[frontmatter.Entry], Str](frontmatter.parse("---\n  bad: indent\n---\n"))
    );
    let md = markdown.analyze(doc);
    let blk_ok = match md.blocks {
        List.Item { value: let b, rest: List.Empty {} } => text.both(b.lang == "spore", b.line_no == 14),
        _ => false,
    };
    if fm_ok,
    fm_err,
    text.length[Str](md.links) == 2,
    text.contains_str(md.links, "https://example.com"),
    text.contains_str(md.links, "refs/a.md#intro"),
    text.contains_str(md.slugs, "spore-formal-contract-spore-verify"),
    text.contains_str(md.slugs, "linked-section"),
    text.contains_str(md.slugs, "repeated"),
    text.contains_str(md.slugs, "repeated-1"),
    blk_ok {
        true
    } else {
        false
    }
}

type CliCfg {
    field dry_run: Bool;
    field target: Str;
}

fn test_cli_parse_flags() -> Bool {
    let parse_cfg = (args: List[Str]) => cli.parse_flags[CliCfg](
        args,
        CliCfg { dry_run: false, target: "" },
        ["--target"],
        (c, f) => if f == "--dry-run" {
            result.ok[CliCfg, Str](CliCfg { dry_run: true, target: c.target })
        } else {
            result.err[CliCfg, Str](text.cat2("unknown: ", f))
        },
        (c, _, v) => result.ok[CliCfg, Str](CliCfg { dry_run: c.dry_run, target: v })
    );
    let ok_both = match parse_cfg(["--dry-run", "--target=native"]) {
        cli.ParseOutcome.Ok { value: let cfg } => text.both(cfg.dry_run, cfg.target == "native"),
        _ => false,
    };
    let ok_help = match parse_cfg(["--help"]) {
        cli.ParseOutcome.Help {} => true,
        _ => false,
    };
    let bad_missing = match parse_cfg(["--target"]) {
        cli.ParseOutcome.Err { ... } => true,
        _ => false,
    };
    if ok_both, ok_help, bad_missing { true } else { false }
}

fn test_utf8_to_json_pipeline() -> Bool {
    let raw = [123u8, 34u8, 110u8, 34u8, 58u8, 55u8, 125u8];
    let decoded = result.map_err[Str, utf8.DecodeError, Str, Pure](utf8.decode(raw), e => e.reason);
    let parsed = result.bind[Str, json.Value, Str, Pure](decoded, json.parse);
    match parsed {
        result.Result.Ok { value: json.Value.Object { members: let ms } } =>
            match json.object_get(ms, "n") {
                Option.Some { value: json.Value.Integer { value: let n } } => n == 7,
                _ => false,
            },
        _ => false,
    }
}

fn test_json_surrogate_pairs() -> Bool {
    let accepts = (s: Str, expected: Str) => match json.parse(s) {
        result.Result.Ok { value: let v } => json.stringify(v) == expected,
        _ => false,
    };
    let rejects = (s: Str) => result.is_err[json.Value, Str](json.parse(s));
    let endpoints = match json.parse("\"\\uD800\\uDC00\\udbff\\udfff\"") {
        result.Result.Ok { value: json.Value.Text { value: let s } } => match Str.scalars(s) {
            List.Item { value: let lo, rest: List.Item { value: let hi, rest: List.Empty {} } } =>
                text.both(Scalar.to_int(lo) == 65536, Scalar.to_int(hi) == 1114111),
            _ => false,
        },
        _ => false,
    };
    if endpoints,
    accepts("{\"\\uD83c\\udF31\":\"a\\uD83D\\uDE00\\u0042\"}", "{\"🌱\":\"a😀B\"}"),
    accepts("\"\\\\ud800\\\\udc00\"", "\"\\\\ud800\\\\udc00\""),
    rejects("\"\\ud800\""),
    rejects("\"\\udc00\""),
    rejects("\"\\udc00\\ud800\""),
    rejects("\"\\ud800\\ud800\""),
    rejects("\"\\ud800\\u0041\""),
    rejects("\"\\ud800\\n\""),
    rejects("\"\\ud800x\\udc00\""),
    rejects("[\"\\ud800\",\"\\udc00\"]"),
    rejects("\"\\ud800\\uDC0"),
    rejects("\"\\ud800\\") {
        true
    } else {
        false
    }
}

fn main() -> Bool {
    let checks = [
        test_list_occurrences(),
        test_list_dependent_evidence(),
        test_result_combinators(),
        test_text_operations(),
        test_utf8_streaming_and_rejections(),
        test_json_parse_and_stringify(),
        test_toml_manifest_and_errors(),
        test_frontmatter_and_markdown(),
        test_cli_parse_flags(),
        test_utf8_to_json_pipeline(),
        test_json_surrogate_pairs(),
    ];
    text.all[Bool](checks, ok => ok)
}

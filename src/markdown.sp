## Pure Markdown analyzer: fenced code blocks, non-image links, and GitHub-style heading slugs.

import text;

## A fenced code block extracted from Markdown along with its info string and 1-based start line.
pub type CodeBlock {
    pub field index: Int;
    pub field lang: Str;
    pub field line_no: Int;
    pub field code: Str;
}

## Result of scanning a Markdown document for fenced code blocks.
pub type FenceScan {
    pub field outside_lines: List[Str];
    pub field blocks: List[CodeBlock];
}

## Single-pass analysis of links, heading slugs, and fenced code blocks.
pub type Document {
    pub field links: List[Str];
    pub field slugs: List[Str];
    pub field blocks: List[CodeBlock];
}

type FenceMode {
    cases {
        Outside;
        Inside {
            pub field lang: Str;
            pub field opener: Str;
            pub field start_line: Int;
            pub field body_rev: List[Str];
        }
    }
}

type FenceAcc {
    pub field line_no: Int;
    pub field block_count: Int;
    pub field outside_rev: List[Str];
    pub field blocks_rev: List[CodeBlock];
    pub field mode: FenceMode;
}

fn step_fence_line(acc: FenceAcc, line: Str) -> FenceAcc {
    let next_line = acc.line_no + 1;
    match acc.mode {
        FenceMode.Outside {} => match text.strip_prefix(line, "```") {
            Option.Some { value: let lang } => FenceAcc {
                line_no: next_line,
                block_count: acc.block_count,
                outside_rev: acc.outside_rev,
                blocks_rev: acc.blocks_rev,
                mode: FenceMode.Inside {
                    lang: text.trim(lang),
                    opener: line,
                    start_line: next_line,
                    body_rev: [],
                },
            },
            Option.None {} => FenceAcc {
                line_no: next_line,
                block_count: acc.block_count,
                outside_rev: text.push[Str](line, acc.outside_rev),
                blocks_rev: acc.blocks_rev,
                mode: FenceMode.Outside {},
            },
        },
        FenceMode.Inside {
            lang: let lang,
            opener: let opener,
            start_line: let start_line,
            body_rev: let body_rev,
        } =>
            if line == "```" {
                let body = text.reverse[Str](body_rev);
                let code = text.cat2(text.trim_end(text.join("\n", body)), "\n");
                let blk = CodeBlock {
                    index: acc.block_count + 1,
                    lang: lang,
                    line_no: start_line,
                    code: code,
                };
                FenceAcc {
                    line_no: next_line,
                    block_count: acc.block_count + 1,
                    outside_rev: text.push[Str]("", acc.outside_rev),
                    blocks_rev: text.push[CodeBlock](blk, acc.blocks_rev),
                    mode: FenceMode.Outside {},
                }
            } else {
                FenceAcc {
                    line_no: next_line,
                    block_count: acc.block_count,
                    outside_rev: acc.outside_rev,
                    blocks_rev: acc.blocks_rev,
                    mode: FenceMode.Inside {
                        lang: lang,
                        opener: opener,
                        start_line: start_line,
                        body_rev: text.push[Str](line, body_rev),
                    },
                }
            },
    }
}

## Splits fenced code blocks from normal Markdown lines.
pub fn scan_fences(md_text: Str) -> FenceScan {
    let acc = List.fold_left[Str, FenceAcc](
        step_fence_line,
        FenceAcc {
            line_no: 1,
            block_count: 0,
            outside_rev: [],
            blocks_rev: [],
            mode: FenceMode.Outside {},
        },
        text.split_lines_preserve(md_text)
    );
    let outside_rev = match acc.mode {
        FenceMode.Outside {} => acc.outside_rev,
        FenceMode.Inside { opener: let opener, body_rev: let body_rev, ... } =>
            List.fold_left[Str, List[Str]](
                (out, l) => text.push[Str](l, out),
                text.push[Str](opener, acc.outside_rev),
                text.reverse[Str](body_rev)
            ),
    };
    FenceScan {
        outside_lines: text.reverse[Str](outside_rev),
        blocks: text.reverse[CodeBlock](acc.blocks_rev),
    }
}

type TickMode {
    cases {
        Normal;
        InTick {
            pub field open_tick: Scalar;
            pub field buf_rev: List[Scalar];
        }
    }
}

type TickAcc {
    pub field out_rev: List[Scalar];
    pub field mode: TickMode;
}

fn step_tick(keep_inner: Bool, acc: TickAcc, c: Scalar) -> TickAcc {
    let is_tick = Scalar.to_int(c) == 96;
    match acc.mode {
        TickMode.Normal {} =>
            if is_tick {
                TickAcc { out_rev: acc.out_rev, mode: TickMode.InTick { open_tick: c, buf_rev: [] } }
            } else {
                TickAcc { out_rev: text.push[Scalar](c, acc.out_rev), mode: TickMode.Normal {} }
            },
        TickMode.InTick { open_tick: let open_tick, buf_rev: let buf_rev } =>
            if is_tick {
                if text.is_empty[Scalar](buf_rev) {
                    TickAcc {
                        out_rev: text.push[Scalar](open_tick, acc.out_rev),
                        mode: TickMode.InTick { open_tick: c, buf_rev: [] },
                    }
                } else {
                    let next_out = if keep_inner {
                        text.push_scalars_rev(acc.out_rev, text.reverse[Scalar](buf_rev))
                    } else {
                        acc.out_rev
                    };
                    TickAcc { out_rev: next_out, mode: TickMode.Normal {} }
                }
            } else {
                TickAcc {
                    out_rev: acc.out_rev,
                    mode: TickMode.InTick {
                        open_tick: open_tick,
                        buf_rev: text.push[Scalar](c, buf_rev),
                    },
                }
            },
    }
}

fn strip_inline_code_scalars(scalars: List[Scalar], keep_inner: Bool) -> List[Scalar] {
    let acc = List.fold_left[Scalar, TickAcc](
        (st, c) => step_tick(keep_inner, st, c),
        TickAcc { out_rev: [], mode: TickMode.Normal {} },
        scalars
    );
    let out_rev = match acc.mode {
        TickMode.Normal {} => acc.out_rev,
        TickMode.InTick { open_tick: let open_tick, buf_rev: let buf_rev } =>
            text.push_scalars_rev(text.push[Scalar](open_tick, acc.out_rev), text.reverse[Scalar](buf_rev)),
    };
    text.reverse[Scalar](out_rev)
}

type LinkMode {
    cases {
        Scan { pub field prev_bang: Bool; }
        InLabel { pub field non_empty: Bool; }
        AfterLabel;
        InTarget { pub field target_rev: List[Scalar]; }
        BeforeTitle { pub field target_rev: List[Scalar]; }
        InTitle { pub field target_rev: List[Scalar]; }
        AfterTitle { pub field target_rev: List[Scalar]; }
    }
}

type LinkAcc {
    pub field mode: LinkMode;
    pub field links_rev: List[Str];
}

fn restart_mode(n: Int) -> LinkMode {
    if n == 33 { LinkMode.Scan { prev_bang: true } }
    else if n == 91 { LinkMode.InLabel { non_empty: false } }
    else { LinkMode.Scan { prev_bang: false } }
}

fn step_link(acc: LinkAcc, c: Scalar) -> LinkAcc {
    let n = Scalar.to_int(c);
    let emit = (target_rev: List[Scalar]) => LinkAcc {
        mode: LinkMode.Scan { prev_bang: false },
        links_rev: text.push[Str](Str.from_scalars(text.reverse[Scalar](target_rev)), acc.links_rev),
    };
    let set_mode = (mode: LinkMode) => LinkAcc { mode: mode, links_rev: acc.links_rev };
    match acc.mode {
        LinkMode.Scan { prev_bang: let prev_bang } =>
            if n == 33 { set_mode(LinkMode.Scan { prev_bang: true }) }
        else if n == 91 {
            set_mode(if prev_bang { LinkMode.Scan { prev_bang: false } } else { LinkMode.InLabel { non_empty: false } })
        } else {
            set_mode(LinkMode.Scan { prev_bang: false })
        },
        LinkMode.InLabel { non_empty: let non_empty } =>
            if n == 93 {
                set_mode(if non_empty { LinkMode.AfterLabel {} } else { LinkMode.Scan { prev_bang: false } })
            } else {
                set_mode(LinkMode.InLabel { non_empty: true })
            },
        LinkMode.AfterLabel {} =>
            set_mode(if n == 40 { LinkMode.InTarget { target_rev: [] } } else { restart_mode(n) }),
        LinkMode.InTarget { target_rev: let target_rev } =>
            if n == 41 {
                if text.is_empty[Scalar](target_rev) { set_mode(LinkMode.Scan { prev_bang: false }) }
                else { emit(target_rev) }
            } else if text.is_space_code(n) {
                if text.is_empty[Scalar](target_rev) { set_mode(LinkMode.Scan { prev_bang: false }) }
                else { set_mode(LinkMode.BeforeTitle { target_rev: target_rev }) }
            } else {
                set_mode(LinkMode.InTarget { target_rev: text.push[Scalar](c, target_rev) })
            },
        LinkMode.BeforeTitle { target_rev: let target_rev } =>
            if text.is_space_code(n) { acc }
        else if n == 34 { set_mode(LinkMode.InTitle { target_rev: target_rev }) }
        else { set_mode(restart_mode(n)) },
        LinkMode.InTitle { target_rev: let target_rev } =>
            if n == 34 { set_mode(LinkMode.AfterTitle { target_rev: target_rev }) } else { acc },
        LinkMode.AfterTitle { target_rev: let target_rev } =>
            if n == 41 { emit(target_rev) } else { set_mode(restart_mode(n)) },
    }
}

fn has_code(xs: List[Scalar], code: Int) -> Bool {
    match xs {
        List.Empty {} => false,
        List.Item { value: let c, rest: let tail } =>
            if Scalar.to_int(c) == code { true } else { has_code(tail, code) },
    }
}

fn links_in_line(line: Str) -> List[Str] {
    let raw = Str.scalars(line);
    if text.not(has_code(raw, 91)) {
        []
    } else {
        let acc = List.fold_left[Scalar, LinkAcc](
            step_link,
            LinkAcc { mode: LinkMode.Scan { prev_bang: false }, links_rev: [] },
            strip_inline_code_scalars(raw, false)
        );
        text.reverse[Str](acc.links_rev)
    }
}

fn extract_links_from_lines(outside_lines: List[Str]) -> List[Str] {
    let rev = List.fold_left[Str, List[Str]](
        (acc, line) => List.fold_left[Str, List[Str]]((o, l) => text.push[Str](l, o), acc, links_in_line(line)),
        [],
        outside_lines
    );
    text.reverse[Str](rev)
}

## Extracts all non-image Markdown link targets outside fenced and inline code.
pub fn extract_links(md_text: Str) -> List[Str] {
    extract_links_from_lines(scan_fences(md_text).outside_lines)
}

type HLinkMode {
    cases {
        Plain;
        Label {
            pub field raw_rev: List[Scalar];
            pub field label_rev: List[Scalar];
        }
        NeedParen {
            pub field raw_rev: List[Scalar];
            pub field label_rev: List[Scalar];
        }
        Url {
            pub field raw_rev: List[Scalar];
            pub field label_rev: List[Scalar];
            pub field non_empty: Bool;
        }
    }
}

type HLinkAcc {
    pub field out_rev: List[Scalar];
    pub field mode: HLinkMode;
}

fn step_heading_link(acc: HLinkAcc, c: Scalar) -> HLinkAcc {
    let n = Scalar.to_int(c);
    let flush = (raw_rev: List[Scalar]) =>
        text.push_scalars_rev(acc.out_rev, text.reverse[Scalar](raw_rev));
    match acc.mode {
        HLinkMode.Plain {} =>
            if n == 91 {
                HLinkAcc { out_rev: acc.out_rev, mode: HLinkMode.Label { raw_rev: [c], label_rev: [] } }
            } else {
                HLinkAcc { out_rev: text.push[Scalar](c, acc.out_rev), mode: HLinkMode.Plain {} }
            },
        HLinkMode.Label { raw_rev: let raw_rev, label_rev: let label_rev } => {
            let next_raw = text.push[Scalar](c, raw_rev);
            if n == 93 {
                if text.is_empty[Scalar](label_rev) {
                    HLinkAcc { out_rev: flush(next_raw), mode: HLinkMode.Plain {} }
                } else {
                    HLinkAcc {
                        out_rev: acc.out_rev,
                        mode: HLinkMode.NeedParen { raw_rev: next_raw, label_rev: label_rev },
                    }
                }
            } else {
                HLinkAcc {
                    out_rev: acc.out_rev,
                    mode: HLinkMode.Label { raw_rev: next_raw, label_rev: text.push[Scalar](c, label_rev) },
                }
            }
        },
        HLinkMode.NeedParen { raw_rev: let raw_rev, label_rev: let label_rev } =>
            if n == 40 {
                HLinkAcc {
                    out_rev: acc.out_rev,
                    mode: HLinkMode.Url {
                        raw_rev: text.push[Scalar](c, raw_rev),
                        label_rev: label_rev,
                        non_empty: false,
                    },
                }
            } else if n == 91 {
                HLinkAcc { out_rev: flush(raw_rev), mode: HLinkMode.Label { raw_rev: [c], label_rev: [] } }
            } else {
                HLinkAcc { out_rev: text.push[Scalar](c, flush(raw_rev)), mode: HLinkMode.Plain {} }
            },
        HLinkMode.Url { raw_rev: let raw_rev, label_rev: let label_rev, non_empty: let non_empty } => {
            let next_raw = text.push[Scalar](c, raw_rev);
            if n == 41 {
                if non_empty {
                    HLinkAcc {
                        out_rev: text.push_scalars_rev(acc.out_rev, text.reverse[Scalar](label_rev)),
                        mode: HLinkMode.Plain {},
                    }
                } else {
                    HLinkAcc { out_rev: flush(next_raw), mode: HLinkMode.Plain {} }
                }
            } else {
                HLinkAcc {
                    out_rev: acc.out_rev,
                    mode: HLinkMode.Url { raw_rev: next_raw, label_rev: label_rev, non_empty: true },
                }
            }
        },
    }
}

fn strip_heading_links(xs: List[Scalar]) -> List[Scalar] {
    let acc = List.fold_left[Scalar, HLinkAcc](
        step_heading_link,
        HLinkAcc { out_rev: [], mode: HLinkMode.Plain {} },
        xs
    );
    let out_rev = match acc.mode {
        HLinkMode.Plain {} => acc.out_rev,
        HLinkMode.Label { raw_rev: let raw_rev, ... } =>
            text.push_scalars_rev(acc.out_rev, text.reverse[Scalar](raw_rev)),
        HLinkMode.NeedParen { raw_rev: let raw_rev, ... } =>
            text.push_scalars_rev(acc.out_rev, text.reverse[Scalar](raw_rev)),
        HLinkMode.Url { raw_rev: let raw_rev, ... } =>
            text.push_scalars_rev(acc.out_rev, text.reverse[Scalar](raw_rev)),
    };
    text.reverse[Scalar](out_rev)
}

fn parse_hashes(xs: List[Scalar], count: Int) -> Option[Str] {
    match xs {
        List.Empty {} => Option[Str].None {},
        List.Item { value: let c, rest: let tail } => {
            let n = Scalar.to_int(c);
            if n == 35 {
                if count < 6 { parse_hashes(tail, count + 1) } else { Option[Str].None {} }
            } else if count >= 1, text.is_space_code(n) {
                let raw = text.trim_scalars(tail);
                if text.is_empty[Scalar](raw) { Option[Str].None {} }
                else { Option[Str].Some { value: Str.from_scalars(raw) } }
            } else {
                Option[Str].None {}
            }
        },
    }
}

type SlugCollapseAcc {
    pub field in_space: Bool;
    pub field out_rev: List[Scalar];
}

fn slugify_heading(raw: Str) -> Str {
    let cleaned = strip_heading_links(strip_inline_code_scalars(Str.scalars(raw), true));
    match Scalar.try_from_int(45) {
        Option.None {} => "",
        Option.Some { value: let hyphen } => {
            let collapsed = List.fold_left[Scalar, SlugCollapseAcc](
                (acc, c) => {
                    let low = text.to_ascii_lower_scalar(c);
                    let n = Scalar.to_int(low);
                    if text.is_space_code(n) {
                        if acc.in_space { acc }
                        else { SlugCollapseAcc { in_space: true, out_rev: text.push[Scalar](hyphen, acc.out_rev) } }
                    } else if text.either(n == 45, text.is_word_code(n)) {
                        SlugCollapseAcc { in_space: false, out_rev: text.push[Scalar](low, acc.out_rev) }
                    } else {
                        acc
                    }
                },
                SlugCollapseAcc { in_space: false, out_rev: [] },
                cleaned
            );
            let trimmed = text.trim_both_by(
                c => Scalar.to_int(c) == 45,
                text.reverse[Scalar](collapsed.out_rev)
            );
            Str.from_scalars(trimmed)
        },
    }
}

type SlugCount {
    pub field base: Str;
    pub field count: Int;
}

type SlugAcc {
    pub field counts: List[SlugCount];
    pub field slugs_rev: List[Str];
}

fn heading_slugs_from_lines(outside_lines: List[Str]) -> List[Str] {
    let acc = List.fold_left[Str, SlugAcc](
        (st, line) => match parse_hashes(Str.scalars(line), 0) {
            Option.None {} => st,
            Option.Some { value: let raw } => {
                let base = slugify_heading(raw);
                let prev_opt = List.fold_left[SlugCount, Option[Int]](
                    (found, e) => if e.base == base { Option[Int].Some { value: e.count } } else { found },
                    Option[Int].None {},
                    st.counts
                );
                match prev_opt {
                    Option.None {} => SlugAcc {
                        counts: text.push[SlugCount](SlugCount { base: base, count: 0 }, st.counts),
                        slugs_rev: text.push[Str](base, st.slugs_rev),
                    },
                    Option.Some { value: let prev } => {
                        let next_n = prev + 1;
                        let updated = List.map[SlugCount, SlugCount](
                            e => if e.base == base { SlugCount { base: base, count: next_n } } else { e },
                            st.counts
                        );
                        SlugAcc {
                            counts: updated,
                            slugs_rev: text.push[Str](text.cat3(base, "-", text.int_to_str(next_n)), st.slugs_rev),
                        }
                    },
                }
            },
        },
        SlugAcc { counts: [], slugs_rev: [] },
        outside_lines
    );
    text.reverse[Str](acc.slugs_rev)
}

## Computes GitHub-style heading anchor slugs with `-1`, `-2` deduplication suffixes.
pub fn heading_slugs(md_text: Str) -> List[Str] {
    heading_slugs_from_lines(scan_fences(md_text).outside_lines)
}

## Analyzes a Markdown document in a single fence scan, returning links, slugs, and code blocks.
pub fn analyze(md_text: Str) -> Document {
    let scanned = scan_fences(md_text);
    Document {
        links: extract_links_from_lines(scanned.outside_lines),
        slugs: heading_slugs_from_lines(scanned.outside_lines),
        blocks: scanned.blocks,
    }
}

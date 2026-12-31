# spore-lang/x

Official incubation and extended standard packages for [Spore](https://github.com/spore-lang/spore), inspired by `moonbitlang/x` and `golang.org/x`.

`x` keeps foundational pure-Spore utilities and structured format parsers out of the compiler-embedded `stdlib/`, letting APIs iterate rapidly in `0.0.1-alpha` before stabilizing into core or dedicated registry packages.

## Modules

| Module | Description |
| --- | --- |
| `result` | Generic `Result[A, E]` with purity-polymorphic `bind`, `map`, `map_err`, `try_fold`, and monad identity proofs |
| [`list`](src/list.sp) | Proofs for `List.append`, occurrence witnesses, and per-position evidence |
| `text` | `Str`, `Scalar`, `List`, `Bool`, and decimal integer utilities |
| `utf8` | Verified streaming UTF-8 decoder with chunk-associativity proof |
| `json` | Strict RFC 8259 JSON parser and compact serializer (`Value`, `parse`, `stringify`) |
| `toml` | Pure Spore TOML parser sharing `json.Value` (tables, dotted keys, `[[array]]`, inline tables, multiline strings) |
| `frontmatter` | YAML frontmatter parser (`---` delimiters, quotes, folded/literal block scalars) |
| `markdown` | Fenced code block scanner, non-image link extractor, and GitHub-style heading slugger |
| `cli` | Pure single-pass CLI flag/option parser (`parse_flags`) |

## Usage

Pin `x` in `spore.toml`:

```toml
[dependencies]
x = { git = "https://github.com/spore-lang/x", rev = "<40-char-commit-sha>" }
```

Then import any exposed module directly:

```spore
import json;
import result;
import toml;
```

### Selecting a repeated entry

`list.Member[A, xs, x]` identifies one occurrence of `x` by the entries before and after it. No equality test is needed. Here the two copies of `"intro"` have different offsets.

```spore
import list;

fn second_offset() -> Int {
    let xs = ["intro", "loop", "intro", "end"];
    let second = list.at(["intro", "loop"], "intro", ["end"]);
    let offsets = list.All.build(xs, _ => Int, (_, h) => List.length(h.before));
    list.All.get(offsets, second)
}
```

`second_offset()` returns `2`. In the same example, `list.erase(second)` keeps the first `"intro"` and returns `["intro", "loop", "end"]`. For recursive proofs, `list.here` selects the head and `list.later` carries a selection through a prepended entry.

`list.All.build(xs, p, choose)` stores a witness of type `p(x)` for each occurrence of `x`. The type can depend on the element. For example, `p(x)` can be `list.Member[Str, xs, x]` itself.

The [consumer proofs](tests/consumer/src/main.sp) use `list.append_empty` to prove that erasing a final entry restores the prefix and combine `list.append_assoc` with `utf8.chunks` to regroup a byte stream.

## Development

```sh
spore format --check src tests
spore check --deny-warnings tests/consumer/spore.toml
spore test tests/consumer/spore.toml
spore run --interpret tests/consumer/spore.toml
spore run tests/consumer/spore.toml
```

Or via `mise`:

```sh
mise run check
mise run test
```

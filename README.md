# spore-lang/x

Official incubation and extended standard packages for [Spore](https://github.com/spore-lang/spore), inspired by `moonbitlang/x` and `golang.org/x`.

`x` keeps foundational pure-Spore utilities and structured format parsers out of the compiler-embedded `stdlib/`, letting APIs iterate rapidly in `0.0.1-alpha` before stabilizing into core or dedicated registry packages.

## Modules

| Module | Description |
| --- | --- |
| `result` | Generic `Result[A, E]` with purity-polymorphic `bind`, `map`, `map_err`, `try_fold`, and monad identity proofs |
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

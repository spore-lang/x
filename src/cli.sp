## Pure single-pass CLI flag and option parser.

import result;
import text;

## Outcome of parsing CLI flags for a subcommand.
pub type ParseOutcome[A: Type] {
    cases {
        Help;
        Ok { pub field value: A; }
        Err { pub field message: Str; }
    }
}

type FlagAcc[A: Type] {
    cases {
        Help;
        State {
            pub field pending: Str;
            pub field opts: A;
        }
    }
}

## Parses boolean flags, `--opt value`, `--opt=value`, and `-h`/`--help` in a single pass.
pub fn parse_flags[A: Type](
    args: List[Str],
    initial: A,
    value_flags: List[Str],
    on_flag: (A, Str) -> result.Result[A, Str],
    on_value: (A, Str, Str) -> result.Result[A, Str]
) -> ParseOutcome[A] {
    let step = (acc: FlagAcc[A], tok: Str) => match acc {
        FlagAcc.Help {} => result.ok[FlagAcc[A], Str](acc),
        FlagAcc.State { pending: let pending, opts: let opts } =>
            if text.not(pending == "") {
                result.map[A, FlagAcc[A], Str, Pure](
                    on_value(opts, pending, tok),
                    next => FlagAcc[A].State { pending: "", opts: next }
                )
            } else if text.either(tok == "-h", tok == "--help") {
                result.ok[FlagAcc[A], Str](FlagAcc[A].Help {})
            } else if text.contains_str(value_flags, tok) {
                result.ok[FlagAcc[A], Str](FlagAcc[A].State { pending: tok, opts: opts })
            } else {
                match text.split_once_code(tok, 61) {
                    text.SplitResult.Split { before: let k, after: let v } =>
                        if text.contains_str(value_flags, k) {
                            result.map[A, FlagAcc[A], Str, Pure](
                                on_value(opts, k, v),
                                next => FlagAcc[A].State { pending: "", opts: next }
                            )
                        } else {
                            result.err[FlagAcc[A], Str](text.cat2("unknown option: ", tok))
                        },
                    text.SplitResult.NotFound {} => result.map[A, FlagAcc[A], Str, Pure](
                        on_flag(opts, tok),
                        next => FlagAcc[A].State { pending: "", opts: next }
                    ),
                }
            },
    };
    match result.try_fold[Str, FlagAcc[A], Str, Pure](
        step,
        FlagAcc[A].State { pending: "", opts: initial },
        args
    ) {
        result.Result.Err { error: let msg } => ParseOutcome[A].Err { message: msg },
        result.Result.Ok { value: FlagAcc.Help {} } => ParseOutcome[A].Help {},
        result.Result.Ok { value: FlagAcc.State { pending: let pending, opts: let opts } } =>
            if text.not(pending == "") {
                ParseOutcome[A].Err { message: text.cat2(pending, " requires a value") }
            } else {
                ParseOutcome[A].Ok { value: opts }
            },
    }
}

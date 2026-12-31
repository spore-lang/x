## Generic Result[A, E] with purity-polymorphic combinators and algebraic identity proofs.

## A value representing either success (`Ok`) or failure (`Err`).
pub type Result[A: Type, E: Type] {
    cases {
        ## Carries a successful value.
        Ok { pub field value: A; }
        ## Carries a failure value.
        Err { pub field error: E; }
    }
}

## Wraps a value in `Result.Ok`.
pub open fn ok[A: Type, E: Type](value: A) -> Result[A, E] {
    Result[A, E].Ok { value: value }
}

## Wraps an error in `Result.Err`.
pub open fn err[A: Type, E: Type](error: E) -> Result[A, E] {
    Result[A, E].Err { error: error }
}

## Returns `true` when the result is `Ok`.
pub fn is_ok[A: Type, E: Type](r: Result[A, E]) -> Bool {
    match r {
        Result.Ok { ... } => true,
        Result.Err { ... } => false,
    }
}

## Returns `true` when the result is `Err`.
pub fn is_err[A: Type, E: Type](r: Result[A, E]) -> Bool {
    match r {
        Result.Ok { ... } => false,
        Result.Err { ... } => true,
    }
}

## Returns the inner value on `Ok`, or `fallback` on `Err`.
pub fn unwrap_or[A: Type, E: Type](r: Result[A, E], fallback: A) -> A {
    match r {
        Result.Ok { value: let v } => v,
        Result.Err { ... } => fallback,
    }
}

## Chains a fallible computation across `Result`, polymorphic over callback purity.
pub open fn bind[A: Type, B: Type, E: Type, p: Purity](
    r: Result[A, E],
    f: A -[p]-> Result[B, E]
) -[p]-> Result[B, E] {
    match r {
        Result.Err { error: let e } => Result[B, E].Err { error: e },
        Result.Ok { value: let v } => f(v),
    }
}

## Transforms the `Ok` value while preserving any `Err`, polymorphic over purity.
pub open fn map[A: Type, B: Type, E: Type, p: Purity](
    r: Result[A, E],
    f: A -[p]-> B
) -[p]-> Result[B, E] {
    match r {
        Result.Err { error: let e } => Result[B, E].Err { error: e },
        Result.Ok { value: let v } => Result[B, E].Ok { value: f(v) },
    }
}

## Transforms the `Err` payload while preserving any `Ok`, polymorphic over purity.
pub open fn map_err[A: Type, E: Type, F: Type, p: Purity](
    r: Result[A, E],
    f: E -[p]-> F
) -[p]-> Result[A, F] {
    match r {
        Result.Ok { value: let v } => Result[A, F].Ok { value: v },
        Result.Err { error: let e } => Result[A, F].Err { error: f(e) },
    }
}

## Short-circuiting left fold over a list, stopping at the first `Err`.
pub fn try_fold[X: Type, S: Type, E: Type, p: Purity](
    step: (S, X) -[p]-> Result[S, E],
    initial: S,
    xs: List[X]
) -[p]-> Result[S, E] {
    match xs {
        List.Empty {} => Result[S, E].Ok { value: initial },
        List.Item { value: let x, rest: let rest } => match step(initial, x) {
            Result.Err { error: let e } => Result[S, E].Err { error: e },
            Result.Ok { value: let next } => try_fold[X, S, E, p](step, next, rest),
        },
    }
}

## Pure specialization of `bind`, reducing definitionally in compile-time proofs.
pub open fn and_then[A: Type, B: Type, E: Type](
    r: Result[A, E],
    f: A -> Result[B, E]
) -> Result[B, E] {
    match r {
        Result[A, E].Err { error: let e } => Result[B, E].Err { error: e },
        Result[A, E].Ok { value: let v } => f(v),
    }
}

## Proves the left identity law `and_then(ok(x), f) ~= f(x)`.
pub fn proof_left_id[A: Type, B: Type, E: Type](
    x: A,
    f: A -> Result[B, E]
) -> (and_then[A, B, E](ok[A, E](x), f) ~= f(x)) {
    refl(f(x))
}

## Proves the right identity law `and_then(r, ok) ~= r`.
pub fn proof_right_id[A: Type, E: Type](
    r: Result[A, E]
) -> (and_then[A, A, E](r, ok[A, E]) ~= r) {
    match r {
        Result[A, E].Ok { value: let v } => refl(Result[A, E].Ok { value: v }),
        Result[A, E].Err { error: let e } => refl(Result[A, E].Err { error: e }),
    }
}

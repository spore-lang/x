## Laws for list concatenation and evidence indexed by occurrence.

open fn@<u> cons[A: Type@<u>](x: A, xs: List[A]) -> List[A] {
    List[A].Item { value: x, rest: xs }
}

## Appending the empty list on the right preserves the list.
pub fn@<u> append_empty[A: Type@<u>](xs: List[A]) -> (List.append(xs, []) ~= xs) {
    match xs {
        List.Empty {} => refl(List[A].Empty {}),
        List.Item { value: let x, rest: let tail } => Id.map(t => cons(x, t), append_empty(tail)),
    }
}

## Regroups three lists without changing their concatenation.
## Reduction on known prefixes lets callers compute the split proofs used by `All.build`.
pub open fn@<u> append_assoc[A: Type@<u>](xs: List[A], ys: List[A], zs: List[A]) -> (
    List.append(List.append(xs, ys), zs) ~= List.append(xs, List.append(ys, zs))
) {
    match xs {
        List.Empty {} => refl(List.append(ys, zs)),
        List.Item { value: let x, rest: let tail } => Id.map(t => cons(x, t), append_assoc(tail, ys, zs)),
    }
}

## A specific occurrence of `x` in `xs`. Equal values can have different witnesses.
pub type@<u> Member[A: Type@<u>, xs: List[A], x: A] {
    ## Entries before this occurrence, in list order.
    pub field before: List[A];
    ## Entries after this occurrence.
    pub field after: List[A];
    ## Reinserting `x` between the two parts recovers `xs`.
    pub field split: xs ~= List.append(before, List[A].Item { value: x, rest: after });
}

## Selects the occurrence of `x` between `before` and `after`.
pub open fn@<u> at[A: Type@<u>](
    before: List[A], x: A, after: List[A]
) -> Member[A, List.append(before, List[A].Item { value: x, rest: after }), x] {
    let xs = List.append(before, cons(x, after));
    Member[A, xs, x] { before: before, after: after, split: refl(xs) }
}

## Selects the first position of a nonempty list.
pub open fn@<u> here[A: Type@<u>](x: A, tail: List[A]) -> Member[A, List[A].Item { value: x, rest: tail }, x] {
    at([], x, tail)
}

## Keeps the selected occurrence when `y` is prepended, even if `y` equals `x`.
pub open fn@<u> later[A: Type@<u>, tail: List[A], x: A](
    y: A, h: Member[A, tail, x]
) -> Member[A, List[A].Item { value: y, rest: tail }, x] {
    Member[A, List[A].Item { value: y, rest: tail }, x] {
        before: cons(y, h.before),
        after: h.after,
        split: Id.map(xs => cons(y, xs), h.split)
    }
}

## Removes only the selected occurrence, preserving the order of all other entries.
pub open fn@<u> erase[A: Type@<u>, xs: List[A], x: A](h: Member[A, xs, x]) -> List[A] {
    List.append(h.before, h.after)
}

open fn@<u> Entries[A: Type@<u>](xs: List[A], p: A -> Type) -> Type {
    List.induct[A](_ => Type, Unit, (x, _, rest) => (: p(x), : rest), xs)
}

# Carry the split so that every call to choose refers to the original list.
open fn@<u> prove_from[A: Type@<u>](
    xs: List[A], p: A -> Type, choose: (x: A, h: Member[A, xs, x]) -> p(x),
    before: List[A], ys: List[A], split: xs ~= List.append(before, ys)
) -> Entries(ys, p) {
    match ys {
        List.Empty {} => (),
        List.Item { value: let x, rest: let tail } => {
            let h = Member[A, xs, x] { before: before, after: tail, split: split };
            let next = Id.compose(split, Id.reverse(append_assoc(before, [x], tail)));
            (choose(x, h), prove_from(xs, p, choose, List.append(before, [x]), tail, next))
        },
    }
}

open fn@<u> fetch[A: Type@<u>](
    p: A -> Type, before: List[A], x: A, after: List[A], all: Entries(List.append(before, cons(x, after)), p)
) -> p(x) {
    match before {
        List.Empty {} => {
            let (let head, _) = all;
            head
        },
        List.Item { rest: let tail, ... } => {
            let (_, let rest) = all;
            fetch(p, tail, x, after, rest)
        },
    }
}

## One witness of `p(x)` per occurrence of `x`, in list order.
pub type@<u> All[A: Type@<u>, xs: List[A], p: A -> Type] {
    field entries: Entries(xs, p);

    ## The empty list carries evidence for every predicate.
    pub open fn@<v> empty[A: Type@<v>](p: A -> Type) -> All[A, [], p] {
        All[A, [], p] { entries: () }
    }

    ## Builds evidence for the whole list, giving the callback each entry and its position.
    ## Constructing all prefixes in list order copies a quadratic number of list nodes.
    pub open fn@<v> build[A: Type@<v>](
        xs: List[A], p: A -> Type, choose: (x: A, h: Member[A, xs, x]) -> p(x)
    ) -> All[A, xs, p] {
        All[A, xs, p] { entries: prove_from(xs, p, choose, [], xs, refl(xs)) }
    }

    ## Retrieves the evidence for the occurrence selected by `h` without comparing values.
    pub open fn@<v> get[A: Type@<v>, xs: List[A], x: A, p: A -> Type](
        all: All[A, xs, p], h: Member[A, xs, x]
    ) -> p(x) {
        fetch(p, h.before, x, h.after, Id.transport(ys => Entries(ys, p), h.split, all.entries))
    }
}

## Pure Unicode string, scalar, list, Boolean, and integer formatting utilities.

## Boolean negation.
pub fn not(b: Bool) -> Bool {
    if b { false } else { true }
}

## Boolean conjunction.
pub fn both(a: Bool, b: Bool) -> Bool {
    if a, b { true } else { false }
}

## Boolean disjunction.
pub fn either(a: Bool, b: Bool) -> Bool {
    if a { true } else { b }
}

## Boolean equality.
pub fn bool_eq(a: Bool, b: Bool) -> Bool {
    if a { b } else { not(b) }
}

## Reverses a list in linear time.
pub fn reverse[A: Type](xs: List[A]) -> List[A] {
    List.fold_left[A, List[A]]((acc, x) => List[A].Item { value: x, rest: acc }, [], xs)
}

## Counts the elements in a list.
pub fn length[A: Type](xs: List[A]) -> Int {
    List.fold_left[A, Int]((n, _) => n + 1, 0, xs)
}

## Returns `true` when the list is empty.
pub fn is_empty[A: Type](xs: List[A]) -> Bool {
    match xs {
        List.Empty {} => true,
        _ => false,
    }
}

## Prepends an element onto a list.
pub fn push[A: Type](x: A, xs: List[A]) -> List[A] {
    List[A].Item { value: x, rest: xs }
}

## Keeps elements satisfying `pred`, preserving input order.
pub fn filter[A: Type](xs: List[A], pred: A -> Bool) -> List[A] {
    reverse[A](List.fold_left[A, List[A]]((acc, x) => if pred(x) { push[A](x, acc) } else { acc }, [], xs))
}

## Returns `true` when at least one element satisfies `pred`.
pub fn any[A: Type](xs: List[A], pred: A -> Bool) -> Bool {
    List.fold_left[A, Bool]((found, x) => either(found, pred(x)), false, xs)
}

## Returns `true` when every element satisfies `pred`.
pub fn all[A: Type](xs: List[A], pred: A -> Bool) -> Bool {
    List.fold_left[A, Bool]((ok, x) => both(ok, pred(x)), true, xs)
}

## Pushes every scalar from `xs` onto the front of reversed accumulator `acc`.
pub fn push_scalars_rev(acc: List[Scalar], xs: List[Scalar]) -> List[Scalar] {
    List.fold_left[Scalar, List[Scalar]]((inner, c) => push[Scalar](c, inner), acc, xs)
}

## Prepends text to a scalar suffix, sharing the suffix with the result.
pub fn prepend(s: Str, tail: List[Scalar]) -> List[Scalar] {
    if is_empty[Scalar](tail) { Str.scalars(s) } else { List.append[Scalar](Str.scalars(s), tail) }
}

## Concatenates a list of strings in linear time.
pub fn concat(parts: List[Str]) -> Str {
    Str.from_scalars(List.fold_right[Str, List[Scalar]](prepend, [], parts))
}

## Concatenates two strings.
pub fn cat2(a: Str, b: Str) -> Str {
    Str.from_scalars(prepend(a, Str.scalars(b)))
}

## Concatenates three strings.
pub fn cat3(a: Str, b: Str, c: Str) -> Str {
    Str.from_scalars(prepend(a, prepend(b, Str.scalars(c))))
}

## Joins strings with `sep` between adjacent items.
pub fn join(sep: Str, parts: List[Str]) -> Str {
    match parts {
        List.Empty {} => "",
        List.Item { value: let first, rest: let rest } => {
            let separator = Str.scalars(sep);
            let tail = List.fold_right[Str, List[Scalar]](
                (part, acc) => List.append[Scalar](separator, prepend(part, acc)),
                [],
                rest
            );
            Str.from_scalars(prepend(first, tail))
        },
    }
}

## Tests whether a code point is ASCII whitespace (` `, `\t`, `\n`, `\v`, `\f`, `\r`).
pub fn is_space_code(n: Int) -> Bool {
    if n == 32 { true }
    else if n >= 9, n <= 13 { true }
    else { false }
}

## Tests whether a scalar is ASCII whitespace.
pub fn is_space(c: Scalar) -> Bool {
    is_space_code(Scalar.to_int(c))
}

fn drop_while_scalar(pred: Scalar -> Bool, xs: List[Scalar]) -> List[Scalar] {
    match xs {
        List.Empty {} => [],
        List.Item { value: let c, rest: let tail } =>
            if pred(c) { drop_while_scalar(pred, tail) } else { xs },
    }
}

## Trims leading and trailing scalars matching `pred`.
pub fn trim_both_by(pred: Scalar -> Bool, xs: List[Scalar]) -> List[Scalar] {
    let left = drop_while_scalar(pred, xs);
    reverse[Scalar](drop_while_scalar(pred, reverse[Scalar](left)))
}

## Trims leading ASCII whitespace.
pub fn trim_start(s: Str) -> Str {
    Str.from_scalars(drop_while_scalar(is_space, Str.scalars(s)))
}

## Trims trailing ASCII whitespace.
pub fn trim_end(s: Str) -> Str {
    Str.from_scalars(reverse[Scalar](drop_while_scalar(is_space, reverse[Scalar](Str.scalars(s)))))
}

## Trims leading and trailing ASCII whitespace from a scalar list.
pub fn trim_scalars(xs: List[Scalar]) -> List[Scalar] {
    trim_both_by(is_space, xs)
}

## Trims leading and trailing ASCII whitespace.
pub fn trim(s: Str) -> Str {
    Str.from_scalars(trim_scalars(Str.scalars(s)))
}

## Returns `true` when `s` contains only ASCII whitespace.
pub fn is_blank(s: Str) -> Bool {
    is_empty[Scalar](drop_while_scalar(is_space, Str.scalars(s)))
}

## Strips surrounding ASCII single and double quotes.
pub fn strip_quotes(s: Str) -> Str {
    let is_q = (c: Scalar) => either(Scalar.to_int(c) == 34, Scalar.to_int(c) == 39);
    Str.from_scalars(trim_both_by(is_q, Str.scalars(s)))
}

## Strips `prefix` from scalar list `xs`, returning `None` if it does not match.
pub fn strip_prefix_scalars(xs: List[Scalar], prefix: List[Scalar]) -> Option[List[Scalar]] {
    match prefix {
        List.Empty {} => Option[List[Scalar]].Some { value: xs },
        List.Item { value: let p, rest: let pt } => match xs {
            List.Empty {} => Option[List[Scalar]].None {},
            List.Item { value: let x, rest: let xt } =>
                if Scalar.same(x, p) { strip_prefix_scalars(xt, pt) } else { Option[List[Scalar]].None {} },
        },
    }
}

## Tests whether `xs` begins with `prefix`.
pub fn starts_with_scalars(xs: List[Scalar], prefix: List[Scalar]) -> Bool {
    match strip_prefix_scalars(xs, prefix) {
        Option.Some { ... } => true,
        Option.None {} => false,
    }
}

## Tests whether `s` begins with `prefix`.
pub fn starts_with(s: Str, prefix: Str) -> Bool {
    starts_with_scalars(Str.scalars(s), Str.scalars(prefix))
}

## Tests whether `s` ends with `suffix`.
pub fn ends_with(s: Str, suffix: Str) -> Bool {
    starts_with_scalars(reverse[Scalar](Str.scalars(s)), reverse[Scalar](Str.scalars(suffix)))
}

## Strips `prefix` from `s`, returning `None` if absent.
pub fn strip_prefix(s: Str, prefix: Str) -> Option[Str] {
    match strip_prefix_scalars(Str.scalars(s), Str.scalars(prefix)) {
        Option.None {} => Option[Str].None {},
        Option.Some { value: let rest } => Option[Str].Some { value: Str.from_scalars(rest) },
    }
}

## Strips `suffix` from `s`, returning `None` if absent.
pub fn strip_suffix(s: Str, suffix: Str) -> Option[Str] {
    match strip_prefix_scalars(reverse[Scalar](Str.scalars(s)), reverse[Scalar](Str.scalars(suffix))) {
        Option.None {} => Option[Str].None {},
        Option.Some { value: let rev_rest } =>
            Option[Str].Some { value: Str.from_scalars(reverse[Scalar](rev_rest)) },
    }
}

## Tests whether scalar list `hay` contains `needle`.
pub fn contains_scalars(hay: List[Scalar], needle: List[Scalar]) -> Bool {
    match needle {
        List.Empty {} => true,
        _ => match hay {
            List.Empty {} => false,
            List.Item { value: _, rest: let tail } =>
                if starts_with_scalars(hay, needle) { true } else { contains_scalars(tail, needle) },
        },
    }
}

## Tests whether `hay` contains substring `needle`.
pub fn contains(hay: Str, needle: Str) -> Bool {
    contains_scalars(Str.scalars(hay), Str.scalars(needle))
}

## Tests whether string list `xs` contains `target`.
pub fn contains_str(xs: List[Str], target: Str) -> Bool {
    any[Str](xs, item => item == target)
}

## Result of splitting a string on the first occurrence of a delimiter.
pub type SplitResult {
    cases {
        NotFound;
        Split {
            pub field before: Str;
            pub field after: Str;
        }
    }
}

fn split_once_loop(xs: List[Scalar], delim: Int, before_rev: List[Scalar]) -> SplitResult {
    match xs {
        List.Empty {} => SplitResult.NotFound {},
        List.Item { value: let c, rest: let tail } =>
            if Scalar.to_int(c) == delim {
                SplitResult.Split {
                    before: Str.from_scalars(reverse[Scalar](before_rev)),
                    after: Str.from_scalars(tail),
                }
            } else {
                split_once_loop(tail, delim, push[Scalar](c, before_rev))
            },
    }
}

## Splits `s` at the first scalar whose code point equals `delim`.
pub fn split_once_code(s: Str, delim: Int) -> SplitResult {
    split_once_loop(Str.scalars(s), delim, [])
}

type SplitAllAcc {
    pub field parts_rev: List[Str];
    pub field current_rev: List[Scalar];
}

## Splits `s` on every scalar whose code point equals `delim`.
pub fn split_all_code(s: Str, delim: Int) -> List[Str] {
    let acc = List.fold_left[Scalar, SplitAllAcc](
        (st, c) => if Scalar.to_int(c) == delim {
            SplitAllAcc {
                parts_rev: push[Str](Str.from_scalars(reverse[Scalar](st.current_rev)), st.parts_rev),
                current_rev: [],
            }
        } else {
            SplitAllAcc {
                parts_rev: st.parts_rev,
                current_rev: push[Scalar](c, st.current_rev),
            }
        },
        SplitAllAcc { parts_rev: [], current_rev: [] },
        Str.scalars(s)
    );
    reverse[Str](push[Str](Str.from_scalars(reverse[Scalar](acc.current_rev)), acc.parts_rev))
}

## Drops a single trailing `\r` from a reversed line scalar accumulator.
pub fn drop_trailing_cr_rev(rev: List[Scalar]) -> List[Scalar] {
    match rev {
        List.Item { value: let c, rest: let tail } =>
            if Scalar.to_int(c) == 13 { tail } else { rev },
        List.Empty {} => [],
    }
}

## Splits text on `\n`, stripping optional `\r` before `\n`, preserving trailing empty lines.
pub fn split_lines_preserve(s: Str) -> List[Str] {
    let acc = List.fold_left[Scalar, SplitAllAcc](
        (st, c) => if Scalar.to_int(c) == 10 {
            let line = Str.from_scalars(reverse[Scalar](drop_trailing_cr_rev(st.current_rev)));
            SplitAllAcc { parts_rev: push[Str](line, st.parts_rev), current_rev: [] }
        } else {
            SplitAllAcc { parts_rev: st.parts_rev, current_rev: push[Scalar](c, st.current_rev) }
        },
        SplitAllAcc { parts_rev: [], current_rev: [] },
        Str.scalars(s)
    );
    let last = Str.from_scalars(reverse[Scalar](drop_trailing_cr_rev(acc.current_rev)));
    reverse[Str](push[Str](last, acc.parts_rev))
}

## Lexicographic scalar order on scalar lists.
pub fn compare_scalars(xs: List[Scalar], ys: List[Scalar]) -> Int {
    match xs {
        List.Empty {} => match ys {
            List.Empty {} => 0,
            _ => -1,
        },
        List.Item { value: let x, rest: let xt } => match ys {
            List.Empty {} => 1,
            List.Item { value: let y, rest: let yt } =>
                if x == y { compare_scalars(xt, yt) } else { Scalar.to_int(x) - Scalar.to_int(y) },
        },
    }
}

## Lexicographic Unicode scalar order on strings.
pub fn compare_str(a: Str, b: Str) -> Int {
    if a == b { 0 } else { compare_scalars(Str.scalars(a), Str.scalars(b)) }
}

fn insert_sorted_str(x: Str, xs: List[Str]) -> List[Str] {
    match xs {
        List.Empty {} => [x],
        List.Item { value: let y, rest: let tail } =>
            if compare_str(x, y) <= 0 { push[Str](x, xs) } else { push[Str](y, insert_sorted_str(x, tail)) },
    }
}

## Sorts a list of strings in ascending Unicode scalar order.
pub fn sort_strs(xs: List[Str]) -> List[Str] {
    List.fold_left[Str, List[Str]]((acc, x) => insert_sorted_str(x, acc), [], xs)
}

## Tests element-wise equality of two string lists.
pub fn str_list_eq(xs: List[Str], ys: List[Str]) -> Bool {
    match xs {
        List.Empty {} => match ys {
            List.Empty {} => true,
            _ => false,
        },
        List.Item { value: let x, rest: let xt } => match ys {
            List.Empty {} => false,
            List.Item { value: let y, rest: let yt } =>
                if x == y { str_list_eq(xt, yt) } else { false },
        },
    }
}

## Lowercases ASCII `A..=Z`, leaving other scalars unchanged.
pub fn to_ascii_lower_scalar(c: Scalar) -> Scalar {
    let n = Scalar.to_int(c);
    if n >= 65, n <= 90 {
        match Scalar.try_from_int(n + 32) {
            Option.Some { value: let low } => low,
            Option.None {} => c,
        }
    } else {
        c
    }
}

## Tests whether a code point is an ASCII decimal digit (`0..=9`).
pub fn is_digit_code(n: Int) -> Bool {
    if n >= 48, n <= 57 { true } else { false }
}

## Tests whether a code point is a lowercase ASCII hex digit (`0..=9` or `a..=f`).
pub fn is_lower_hex_code(n: Int) -> Bool {
    if n >= 48, n <= 57 { true }
    else if n >= 97, n <= 102 { true }
    else { false }
}

## Tests whether a code point is a word character (ASCII alnum, `_`, or non-punctuation Unicode).
pub fn is_word_code(n: Int) -> Bool {
    if n >= 97, n <= 122 { true }
    else if n >= 65, n <= 90 { true }
    else if n >= 48, n <= 57 { true }
    else if n == 95 { true }
    else if n >= 128 {
        if n >= 8192, n <= 8303 { false }
        else if n >= 12288, n <= 12351 { false }
        else { true }
    } else {
        false
    }
}

# A positive magnitude bounds its own digit count. Stop at the most significant
# digit, so only one predecessor is inspected per digit.
fn digits(bound: Nat, n: Int, tail: List[Scalar]) -> List[Scalar] {
    let base = 10;
    if Nat.Succ { previous: let rest } = bound, Int.is_nonzero(base),
    Option.Some { value: let digit } = Scalar.try_from_int(48 + n % base) {
        let next = push[Scalar](digit, tail);
        if n < base { next } else { digits(rest, n / base, next) }
    } else {
        tail
    }
}

## Prepends the complete decimal representation of `n` to a scalar suffix.
pub fn prepend_int(n: Int, tail: List[Scalar]) -> List[Scalar] {
    if n == 0 { prepend("0", tail) }
    else {
        Int.induct(
            _ => List[Scalar],
            k => digits(k, n, tail),
            k => prepend("-", digits(Nat.Succ { previous: k }, 0 - n, tail)),
            n
        )
    }
}

## Formats an integer in base 10.
pub fn int_to_str(n: Int) -> Str {
    Str.from_scalars(prepend_int(n, []))
}

## Parses a non-empty sequence of ASCII decimal digits into a nonnegative integer.
pub fn parse_nonneg_int(s: Str) -> Option[Int] {
    let xs = Str.scalars(s);
    match xs {
        List.Empty {} => Option[Int].None {},
        _ => List.fold_left[Scalar, Option[Int]](
            (acc, c) => match acc {
                Option.None {} => Option[Int].None {},
                Option.Some { value: let total } => {
                    let n = Scalar.to_int(c);
                    if is_digit_code(n) {
                        Option[Int].Some { value: total * 10 + (n - 48) }
                    } else {
                        Option[Int].None {}
                    }
                },
            },
            Option[Int].Some { value: 0 },
            xs
        ),
    }
}

## Extracts the filename stem before the first `.` after the final `/`.
pub fn file_stem(rel_path: Str) -> Str {
    let base_rev = List.fold_left[Scalar, List[Scalar]](
        (acc, c) => if Scalar.to_int(c) == 47 { [] } else { push[Scalar](c, acc) },
        [],
        Str.scalars(rel_path)
    );
    let base = Str.from_scalars(reverse[Scalar](base_rev));
    match split_once_code(base, 46) {
        SplitResult.Split { before: let stem, ... } => if stem == "" { base } else { stem },
        SplitResult.NotFound {} => base,
    }
}

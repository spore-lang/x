## Verified streaming UTF-8 byte decoder returning Unicode scalars or `Str`.

import numeric;
import os;
import result;
import text;

## Half-open zero-based byte span in the input stream.
pub type Span {
    pub field start: Int;
    pub field end: Int;
}

## UTF-8 decoding failure with exact byte span and diagnostic reason.
pub type DecodeError {
    pub field span: Span;
    pub field reason: Str;
}

## Streaming UTF-8 decoder state preserving partial scalars across chunks.
pub type Decoder {
    cases {
        Ready {
            field at: Int;
            field rev: List[Scalar];
        }
        More {
            field start: Int;
            field at: Int;
            field left: Int;
            field low: Int;
            field high: Int;
            field scalar: Int;
            field rev: List[Scalar];
        }
        Invalid { field span: Span; }
    }
}

## Initial empty UTF-8 decoder state.
pub static initial = Decoder.Ready { at: 0, rev: [] };

fn invalid(start: Int, end: Int) -> Decoder {
    Decoder.Invalid { span: Span { start: start, end: end } }
}

fn emit(start: Int, at: Int, rev: List[Scalar], n: Int) -> Decoder {
    match Scalar.try_from_int(n) {
        Option.Some { value: let sc } => Decoder.Ready { at: at + 1, rev: text.push[Scalar](sc, rev) },
        Option.None {} => invalid(start, at + 1),
    }
}

fn begin(at: Int, rev: List[Scalar], b: Int) -> Decoder {
    if b < 128 {
        emit(at, at, rev, b)
    } else if b < 194 {
        invalid(at, at + 1)
    } else if b < 224 {
        Decoder.More { start: at, at: at + 1, left: 1, low: 128, high: 191, scalar: b - 192, rev: rev }
    } else if b < 240 {
        Decoder.More {
            start: at,
            at: at + 1,
            left: 2,
            low: if b == 224 { 160 } else { 128 },
            high: if b == 237 { 159 } else { 191 },
            scalar: b - 224,
            rev: rev,
        }
    } else if b < 245 {
        Decoder.More {
            start: at,
            at: at + 1,
            left: 3,
            low: if b == 240 { 144 } else { 128 },
            high: if b == 244 { 143 } else { 191 },
            scalar: b - 240,
            rev: rev,
        }
    } else {
        invalid(at, at + 1)
    }
}

fn step(state: Decoder, byte: os.Byte) -> Decoder {
    let v = numeric.U8.to_int(byte);
    match state {
        Decoder.Ready { at: let at, rev: let rev } => begin(at, rev, v),
        Decoder.More {
            start: let start,
            at: let at,
            left: let n,
            low: let lo,
            high: let hi,
            scalar: let acc,
            rev: let rev,
        } => if v >= lo, v <= hi {
            let scalar = 64 * acc + v - 128;
            if n == 1 {
                emit(start, at, rev, scalar)
            } else {
                Decoder.More {
                    start: start,
                    at: at + 1,
                    left: n - 1,
                    low: 128,
                    high: 191,
                    scalar: scalar,
                    rev: rev,
                }
            }
        } else {
            invalid(start, at)
        },
        Decoder.Invalid { ... } => state,
    }
}

## Feeds a chunk of bytes into the decoder.
pub fn feed(state: Decoder, bytes: List[os.Byte]) -> Decoder {
    List.fold_left[os.Byte, Decoder](step, state, bytes)
}

## Proves that chunk boundaries do not affect UTF-8 decoding state.
pub fn chunks(state: Decoder, a: List[os.Byte], b: List[os.Byte]) -> (
    feed(state, List.append[os.Byte](a, b)) ~= feed(feed(state, a), b)
) {
    List.fold_left_append[os.Byte, Decoder](step, state, a, b)
}

## Finalizes the decoder into a list of Unicode scalars or a byte-spanned error.
pub fn finish_scalars(state: Decoder) -> result.Result[List[Scalar], DecodeError] {
    match state {
        Decoder.Ready { rev: let rev, ... } =>
            result.ok[List[Scalar], DecodeError](text.reverse[Scalar](rev)),
        Decoder.More { start: let start, at: let at, ... } =>
            result.err[List[Scalar], DecodeError](DecodeError {
                span: Span { start: start, end: at },
                reason: "truncated UTF-8",
            }),
        Decoder.Invalid { span: let span } =>
            result.err[List[Scalar], DecodeError](DecodeError {
                span: span,
                reason: "invalid UTF-8",
            }),
    }
}

## Finalizes the decoder into a `Str` or a byte-spanned error.
pub fn finish(state: Decoder) -> result.Result[Str, DecodeError] {
    result.map[List[Scalar], Str, DecodeError, Pure](finish_scalars(state), Str.from_scalars)
}

## Decodes a complete UTF-8 byte list into a list of Unicode scalars.
pub fn decode_scalars(bytes: List[os.Byte]) -> result.Result[List[Scalar], DecodeError] {
    finish_scalars(feed(initial, bytes))
}

## Decodes a complete UTF-8 byte list into a `Str`.
pub fn decode(bytes: List[os.Byte]) -> result.Result[Str, DecodeError] {
    finish(feed(initial, bytes))
}

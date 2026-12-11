from std/terminal import ForegroundColor, ansiForegroundColorCode
from std/strformat import fmt
#
export ForegroundColor
export fmt

type
    u8* = uint8
    u16* = uint16
    u32* = uint32
    u64* = uint64

type
    Span*[T] = object
        data*: ptr UncheckedArray[T]
        len*: int

type Name* = array[64, char]

type Yarn* = openArray[char]

type
    Result*[T, E] = object
        case ok*: bool
        of true: item*: T
        of false: error*: E

proc len*[T](s: Span[T]): int =
    s.len

proc toName*(s: Yarn): Name =
    copyMem(addr result[0], unsafeAddr s[0], s.len())

proc `[]`*[T](s: var Span[T], i: int): T =
    assert(i >= 0 and i < s.len)
    s.data[i]

proc `[]`*[T](s: Span[T], i: int): T =
    assert(i >= 0 and i < s.len)
    s.data[i]

proc `[]`*[T; U, V: Ordinal](s: Span[T], x: HSlice[U, V]): Span[T] =
    let a = int(x.a)
    let b = int(x.b)
    let newLen = b - a + 1
    assert(a >= 0 and b < s.len())
    Span[T](
      data: cast[ptr UncheckedArray[T]](addr s.data[a]),
      len: newLen
    )

iterator items*[T](s: Span[T]): lent T =
    var i = 0
    while i < s.len():
        yield s.data[i]
        inc i

iterator pairs*[T](s: Span[T]): tuple[key: int, val: lent T] =
    var i = 0
    while i < s.len:
        yield (i, s.data[i])
        inc i

proc toSpan*(s: string): Span[char] =
    Span[char](
        data: cast[ptr UncheckedArray[char]](cstring(s)),
        len: s.len()
    )

converter toOk*[T, E](x: T): Result[T, E] = Result[T, E](ok: true, item: x)
converter toErr*[T, E](e: E): Result[T, E] = Result[T, E](ok: false, error: e)

template `.?`*[T, E](expr: Result[T, E]): T =
    # expr can be a function call, thus we store the result.
    # If we didn't store the result, it would be immensely
    # slow to run it again and again.
    let x = expr
    # In case of error, we return the error from the parent.
    # Essentially, this works like Rust's ? operator.
    if not x.ok:
        return x.error
    x.item

proc ansiColor*(code: ForegroundColor): string =
    ansiForegroundColorCode(code)

func fnv1a64*(data: openArray[byte | char]): u64 =
    result = 0xcbf29ce484222325'u64
    for b in data:
        result = (result xor u64(b)) * 0x100000001b3'u64

proc goodbye*(): string =
    "\x1b[3m(Believe in yourself, when no else will)\x1b[23m"

proc getOrDefault*[C, T](c: C, i: int, default: T): T =
    if i < c.len():
        c[i]
    else:
        default

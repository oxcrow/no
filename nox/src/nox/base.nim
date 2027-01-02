type
    u8* = uint8
    u16* = uint16
    u32* = uint32
    u64* = uint64

type
    Span*[T] = object
        data*: ptr UncheckedArray[T]
        len*: int

proc bye*(): string =
    "\x1b[3m(Believe in yourself, when no else will)\x1b[23m"

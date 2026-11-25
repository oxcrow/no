package core

import "unsafe"

type Arena struct {
	Buffer []byte
	Offset int
}

func (a *Arena) Alloc[T any](value T) int {
	switch v := any(value).(type) {
	case []byte:
		Die(Todo("alloc-byte"))
		Ignore(v)
	case string:
		Die(Todo("alloc-string"))
		Ignore(v)
	default:
		sizeof := unsafe.Sizeof(value)
		alignof := unsafe.Alignof(value)
		head := a.Offset

		// Calculate the necessary alignment padding and offset the head
		padding := (int(alignof) - head%int(alignof)) % int(alignof)
		head += padding

		if len(a.Buffer)-head < int(sizeof) {
			Dbg(len(a.Buffer), head, len(a.Buffer)-head, sizeof)
			Die(Todo("out-of-memory"))
		}

		ptr := (*byte)(unsafe.Pointer(&value))      // Reinterpret value's address as *byte
		bytes := unsafe.Slice(ptr, sizeof)          // View value's raw memory as []byte
		copy(a.Buffer[head:head+len(bytes)], bytes) // Copy value's data to arena
		a.Offset = head + len(bytes)                // Bump offset

		return head
	}
	return 0
}

func (a *Arena) Reset() {
	a.Offset = 0
}

func (a *Arena) Get[T any](offset int) T {
	return *(*T)(unsafe.Pointer(&a.Buffer[offset]))
}

package mat


Matrix :: struct($T: typeid) {
    rows, cols: int,
    base: [^]T,
    row_major: bool,
}


matrix_init :: proc(
    m: ^Matrix($T),
    rows, cols: int,
    allocator := context.allocator,
    row_major := false
) -> (
    err: runtime.Allocator_Error
) {
    m.base = make([^]T, rows*cols, allocator) or_return
    m.rows = rows
    m.cols = cols
    m.row_major = row_major
    return
}


matrix_destroy :: proc(m: ^Matrix($T), allocator := context.allocator) {
    free(m.base, allocator)
    m^ = {}
}


matrix_clone :: proc(
    m: Matrix($T),
    allocator := context.allocator
) -> (
    new_m: Matrix(T),
    err: runtime.Allocator_Error
) {
    matrix_init(&new_m, m.rows, m.cols, allocator, m.row_major) or_return
    mem.copy(new_m.base, m.base, m.rows*m.cols*size_of(T))
    return
}


matrix_ptr :: #force_inline proc(m: Matrix($T), row, col: int, loc := #caller_location) -> ^T {
    assert(row >= 0 && row < m.rows, loc = loc)
    assert(col >= 0 && col < m.cols, loc = loc)
    if m.row_major {
        return &m.base[col + row*m.cols]
    } else {
        return &m.base[row + col*m.rows]
    }
}


matrix_flatten :: #force_inline proc(m: Matrix($T)) -> []T {
    return m.base[:m.rows*m.cols]
}


matrix_row_slice :: proc(m: Matrix($T), row: int) -> []T {
    assert(m.row_major)
    ptr := cast([^]T)matrix_ptr(m, row, 0)
    return ptr[:m.cols]
}


matrix_col_slice :: proc(m: Matrix($T), col: int) -> []T {
    assert(!m.row_major)
    ptr := cast([^]T)matrix_ptr(m, 0, col)
    return ptr[:m.rows]
}


import "base:runtime"

import "core:mem"

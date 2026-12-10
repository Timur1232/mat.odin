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


// Can be used for `matrix x vector` multiplication
//
// Pass `row_major = false` if vector after matrix:
//     `M x vec`
//
// Pass `row_major = true` if vector before matrix:
//     `vec x M`
//
// Use `matrix_vector_rotate` to rotate vector if needed
matrix_from_slice :: proc(v: []$T, row_major: bool) -> Matrix(T) {
    m: Matrix(T)
    m.base = raw_data(v)
    m.row_major = row_major
    if row_major {
        m.cols = len(v)
        m.rows = 1
    } else {
        m.rows = len(v)
        m.cols = 1
    }
    return m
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


matrix_ptr :: proc(m: Matrix($T), row, col: int, loc := #caller_location) -> ^T {
    assert(row >= 0 && row < m.rows, loc = loc)
    assert(col >= 0 && col < m.cols, loc = loc)
    if m.row_major {
        return &m.base[col + row*m.cols]
    } else {
        return &m.base[row + col*m.rows]
    }
}


matrix_flatten :: proc(m: Matrix($T)) -> []T {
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


matrix_identity :: proc(m: Matrix($T), loc := #caller_location) {
    assert(m.rows == m.cols, "Identity matrix must be square", loc)
    mem.zero(m.base, m.rows*m.cols)
    for i in 0..<m.rows {
        matrix_ptr(m, i, i)^ = 1
    }
}


matrix_vector_rotate :: proc(v: Matrix($T)) -> Matrix(T) {
    assert((v.rows == 1 && v.cols >= 1) || (v.rows >= 1 && v.cols == 1))
    v.rows, v.cols = v.cols, v.rows
    v.row_major = !v.row_major
}


import "base:runtime"

import "core:mem"

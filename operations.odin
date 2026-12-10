package mat


matrix_mul :: proc(m1, m2, result: Matrix($T)) {
    assert(m1.cols == m2.rows)
    assert(result.rows == m1.rows)
    assert(result.cols == m2.cols)

    for row in 0..<result.rows {
        for col in 0..<result.cols {
            sum: f64 = 0
            if m1.row_major && !m2.row_major {
                m1_row := matrix_row_slice(m1, row)
                m2_col := matrix_col_slice(m2, col)
                // TODO: SIMD boost
                for i in 0..<len(m1_row) {
                    sum = math.fmuladd(f64(m1_row[i]), f64(m2_col[i]), sum)
                }
            } else {
                for i in 0..<result.rows {
                    m1_val := matrix_ptr(m1, row, i)^
                    m2_val := matrix_ptr(m2, i, col)^
                    sum = math.fmuladd(f64(m1_val), f64(m2_val), sum)
                }
            }
            matrix_ptr(result, row, col)^ = T(sum)
        }
    }
}


matrix_mul_alloc :: proc(m1, m2: Matrix($T), allocator := context.allocator, row_major := false) -> Matrix(T) {
    result: Matrix(T)
    matrix_init(&result, m1.rows, m2.cols, allocator, row_major)
    matrix_mul(m1, m2, result)
    return result
}


// Transposes square matrix in same memory place
matrix_inplace_transpose_square :: proc(m: Matrix($T)) {
    assert(m.rows == m.cols)
    size := m.rows
    for i in 0..<size {
        for j in i+1..<size {
            m.base[j + i*size], m.base[i + j*size] = m.base[i + j*size], m.base[j + i*size]
        }
    }
}


// Inplace rectangle matrix transpose with little additional memory usage.
//
// Uses temp_allocator by default for allocating memory for the algorithm.
//
// Sources:
// - https://en.wikipedia.org/wiki/In-place_matrix_transposition
// - https://www.geeksforgeeks.org/dsa/inplace-m-x-n-size-matrix-transpose/
matrix_inplace_transpose :: proc(m: ^Matrix($T), allocator := context.temp_allocator) {
    if m.rows == m.cols {
        matrix_inplace_transpose_square(m^)
        return
    }

    if allocator.procedure != nil {
        context.allocator = allocator
    }

    visited := make([]bool, m.rows*m.cols)
    defer delete(visited)

    n := m.rows if m.row_major else m.cols
    nm := m.rows*m.cols - 1
    visited[0] = true
    visited[nm] = true

    i := 1
    for i < nm {
        cycle := i
        tmp := m.base[i]

        for {
            next := n*i % nm
            m.base[next], tmp = tmp, m.base[next]
            visited[i] = true
            i = next
            if i == cycle {
                break
            }
        }

        i = 1
        for i < nm && visited[i] {
            i += 1
        }
    }

    m.rows, m.cols = m.cols, m.rows
}

import "core:math"

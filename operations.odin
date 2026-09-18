package mat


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

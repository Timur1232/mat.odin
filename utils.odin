package mat

matrix_print :: proc(m: Matrix($T), fmt_str := "% 4v", add_line := true) {
    for row in 0..<m.rows {
        for col in 0..<m.cols {
            val := matrix_ptr(m, row, col)^
            fmt.printf(fmt_str, val)
        }
        fmt.println()
    }
    if add_line {
        fmt.println()
    }
}


//
// Parses matrix from whitespace separated values.
//
// Format:
// - first is row count, must be positive non-zero (>0) int;
// - space;
// - second is column count, must be positive non-zero (>0) int;
// - space;
// - the rest is data, separated by space, must be exacly rows*columns components.
//
// Data is assumed to be row major order.
//
// Data type sould coerce to T to be properly parsed by strconv package.
//
matrix_parse_from_string :: proc(
    $T: typeid,
    src: string,
    allocator := context.allocator,
    row_major := false,
    debug_filename := "",
) -> (
    m: Matrix(T),
    ok: bool
) {
    s: scanner.Scanner
    scanner.init(&s, src, debug_filename)

    ok = true

    if tok := scanner.scan(&s); tok != scanner.Int {
        ok = false
        log.errorf("Expected integer for row count, but got %v", scanner.token_text(&s))
        return
    }
    rows := strconv.parse_int(scanner.token_text(&s)) or_return
    if rows <= 0 {
        ok = false
        log.errorf("Row count must be > 0, got %v", rows)
        return
    }

    if tok := scanner.scan(&s); tok != scanner.Int {
        ok = false
        log.errorf("Expected integer for column count, but got %v", scanner.token_text(&s))
        return
    }
    cols := strconv.parse_int(scanner.token_text(&s)) or_return
    if cols <= 0 {
        ok = false
        log.errorf("Column count must be > 0, got %v", cols)
        return
    }

    alloc_err := matrix_init(&m, rows, cols, allocator, row_major)
    if alloc_err != nil {
        ok = false
        return
    }

    defer if !ok {
        matrix_destroy(&m)
    }

    count := 0
    row, col: int

    for tok := scanner.scan(&s); tok != scanner.EOF; tok = scanner.scan(&s) {
        token_text := scanner.token_text(&s)
        if tok == scanner.Int || tok == scanner.Float || (tok == scanner.Ident && (token_text == "true" || token_text == "false")) {
            count += 1
            ti := reflect.type_info_base(type_info_of(T))
            ptr := matrix_ptr(m, row, col)
            parse_and_set_pointer_by_base_type(ptr, token_text, ti) or_return
            col += 1
            if col >= cols {
                row += 1
                col = 0
            }
        } else {
            fmt.eprintfln("Invalid token: %v", scanner.token_string(tok, context.temp_allocator))
            ok = false
            return
        }
    }

    if count != rows*cols {
        fmt.eprintfln("Incorrect size: expected %v, but got %v", rows*cols, count)
        ok = false
    }

    return
}


// Stolen from `<odin-root>/core/flags/internal_rtti.odin` because it is private
@(optimization_mode="favor_size")
@(private)
parse_and_set_pointer_by_base_type :: proc(ptr: rawptr, str: string, type_info: ^runtime.Type_Info) -> bool {
    bounded_int :: proc(value, min, max: i128) -> (result: i128, ok: bool) {
        return value, min <= value && value <= max
    }

    bounded_uint :: proc(value, max: u128) -> (result: u128, ok: bool) {
        return value, value <= max
    }

    // NOTE(Feoramund): This procedure has been written with the goal in mind
    // of generating the least amount of assembly, given that this library is
    // likely to be called once and forgotten.
    //
    // I've rewritten the switch tables below in 3 different ways, and the
    // current one generates the least amount of code for me on Linux AMD64.
    //
    // The other two ways were:
    //
    // - the original implementation: use of parametric polymorphism which led
    //   to dozens of functions generated, one for each type.
    //
    // - a `value, ok` assignment statement with the `or_return` done at the
    //   end of the switch, instead of inline.
    //
    // This seems to be the smallest way for now.

    #partial switch specific_type_info in type_info.variant {
    case runtime.Type_Info_Integer:
        if specific_type_info.signed {
            value := strconv.parse_i128(str) or_return
            switch type_info.id {
            case i8:     (^i8)    (ptr)^ = cast(i8)     bounded_int(value, cast(i128)min(i8),     cast(i128)max(i8)    ) or_return
            case i16:    (^i16)   (ptr)^ = cast(i16)    bounded_int(value, cast(i128)min(i16),    cast(i128)max(i16)   ) or_return
            case i32:    (^i32)   (ptr)^ = cast(i32)    bounded_int(value, cast(i128)min(i32),    cast(i128)max(i32)   ) or_return
            case i64:    (^i64)   (ptr)^ = cast(i64)    bounded_int(value, cast(i128)min(i64),    cast(i128)max(i64)   ) or_return
            case i128:   (^i128)  (ptr)^ = value

            case int:    (^int)   (ptr)^ = cast(int)    bounded_int(value, cast(i128)min(int),    cast(i128)max(int)   ) or_return

            case i16le:  (^i16le) (ptr)^ = cast(i16le)  bounded_int(value, cast(i128)min(i16le),  cast(i128)max(i16le) ) or_return
            case i32le:  (^i32le) (ptr)^ = cast(i32le)  bounded_int(value, cast(i128)min(i32le),  cast(i128)max(i32le) ) or_return
            case i64le:  (^i64le) (ptr)^ = cast(i64le)  bounded_int(value, cast(i128)min(i64le),  cast(i128)max(i64le) ) or_return
            case i128le: (^i128le)(ptr)^ = cast(i128le) bounded_int(value, cast(i128)min(i128le), cast(i128)max(i128le)) or_return

            case i16be:  (^i16be) (ptr)^ = cast(i16be)  bounded_int(value, cast(i128)min(i16be),  cast(i128)max(i16be) ) or_return
            case i32be:  (^i32be) (ptr)^ = cast(i32be)  bounded_int(value, cast(i128)min(i32be),  cast(i128)max(i32be) ) or_return
            case i64be:  (^i64be) (ptr)^ = cast(i64be)  bounded_int(value, cast(i128)min(i64be),  cast(i128)max(i64be) ) or_return
            case i128be: (^i128be)(ptr)^ = cast(i128be) bounded_int(value, cast(i128)min(i128be), cast(i128)max(i128be)) or_return
            }
        } else {
            value := strconv.parse_u128(str) or_return
            switch type_info.id {
            case u8:      (^u8)     (ptr)^ = cast(u8)      bounded_uint(value, cast(u128)max(u8)     ) or_return
            case u16:     (^u16)    (ptr)^ = cast(u16)     bounded_uint(value, cast(u128)max(u16)    ) or_return
            case u32:     (^u32)    (ptr)^ = cast(u32)     bounded_uint(value, cast(u128)max(u32)    ) or_return
            case u64:     (^u64)    (ptr)^ = cast(u64)     bounded_uint(value, cast(u128)max(u64)    ) or_return
            case u128:    (^u128)   (ptr)^ = value

            case uint:    (^uint)   (ptr)^ = cast(uint)    bounded_uint(value, cast(u128)max(uint)   ) or_return
            case uintptr: (^uintptr)(ptr)^ = cast(uintptr) bounded_uint(value, cast(u128)max(uintptr)) or_return

            case u16le:   (^u16le)  (ptr)^ = cast(u16le)   bounded_uint(value, cast(u128)max(u16le)  ) or_return
            case u32le:   (^u32le)  (ptr)^ = cast(u32le)   bounded_uint(value, cast(u128)max(u32le)  ) or_return
            case u64le:   (^u64le)  (ptr)^ = cast(u64le)   bounded_uint(value, cast(u128)max(u64le)  ) or_return
            case u128le:  (^u128le) (ptr)^ = cast(u128le)  bounded_uint(value, cast(u128)max(u128le) ) or_return

            case u16be:   (^u16be)  (ptr)^ = cast(u16be)   bounded_uint(value, cast(u128)max(u16be)  ) or_return
            case u32be:   (^u32be)  (ptr)^ = cast(u32be)   bounded_uint(value, cast(u128)max(u32be)  ) or_return
            case u64be:   (^u64be)  (ptr)^ = cast(u64be)   bounded_uint(value, cast(u128)max(u64be)  ) or_return
            case u128be:  (^u128be) (ptr)^ = cast(u128be)  bounded_uint(value, cast(u128)max(u128be) ) or_return
            }
        }

    case runtime.Type_Info_Rune:
        if utf8.rune_count_in_string(str) != 1 {
            return false
        }

        (^rune)(ptr)^ = utf8.rune_at_pos(str, 0)

    case runtime.Type_Info_Float:
        value := strconv.parse_f64(str) or_return
        switch type_info.id {
        case f16:   (^f16)  (ptr)^ = cast(f16)   value
        case f32:   (^f32)  (ptr)^ = cast(f32)   value
        case f64:   (^f64)  (ptr)^ =             value

        case f16le: (^f16le)(ptr)^ = cast(f16le) value
        case f32le: (^f32le)(ptr)^ = cast(f32le) value
        case f64le: (^f64le)(ptr)^ = cast(f64le) value

        case f16be: (^f16be)(ptr)^ = cast(f16be) value
        case f32be: (^f32be)(ptr)^ = cast(f32be) value
        case f64be: (^f64be)(ptr)^ = cast(f64be) value
        }

    case runtime.Type_Info_Complex:
        value := strconv.parse_complex128(str) or_return
        switch type_info.id {
        case complex32:  (^complex32) (ptr)^ = (complex32)(value)
        case complex64:  (^complex64) (ptr)^ = (complex64)(value)
        case complex128: (^complex128)(ptr)^ = value
        }

    case runtime.Type_Info_Quaternion:
        value := strconv.parse_quaternion256(str) or_return
        switch type_info.id {
        case quaternion64:  (^quaternion64) (ptr)^ = (quaternion64)(value)
        case quaternion128: (^quaternion128)(ptr)^ = (quaternion128)(value)
        case quaternion256: (^quaternion256)(ptr)^ = value
        }

    case runtime.Type_Info_String:
        assert(specific_type_info.encoding == .UTF_8)

        if specific_type_info.is_cstring {
            cstr_ptr := (^cstring)(ptr)
            if cstr_ptr != nil {
                // Prevent memory leaks from us setting this value multiple times.
                delete(cstr_ptr^)
            }
            cstr_ptr^ = strings.clone_to_cstring(str)
        } else {
            (^string)(ptr)^ = str
        }

    case runtime.Type_Info_Boolean:
        value := strconv.parse_bool(str) or_return
        switch type_info.id {
        case bool: (^bool)(ptr)^ =     value
        case b8:   (^b8)  (ptr)^ =  b8(value)
        case b16:  (^b16) (ptr)^ = b16(value)
        case b32:  (^b32) (ptr)^ = b32(value)
        case b64:  (^b64) (ptr)^ = b64(value)
        }

    case runtime.Type_Info_Bit_Set:
        // Parse a string of 1's and 0's, from left to right,
        // least significant bit to most significant bit.
        value: u128

        // NOTE: `upper` is inclusive, i.e: `0..=31`
        max_bit_index := u128(1 + specific_type_info.upper - specific_type_info.lower)
        bit_index := u128(0)
        #no_bounds_check for string_index in 0..<uint(len(str)) {
            if bit_index == max_bit_index {
                // The string's too long for this bit_set.
                return false
            }

            switch str[string_index] {
            case '1':
                value |= 1 << bit_index
                bit_index += 1
            case '0':
                bit_index += 1
                continue
            case '_':
                continue
            case:
                return false
            }
        }

        if specific_type_info.underlying != nil {
            set_unbounded_integer_by_type(ptr, value, specific_type_info.underlying.id)
        } else {
            switch 8*type_info.size {
            case 8:   (^u8)  (ptr)^ = cast(u8)   value
            case 16:  (^u16) (ptr)^ = cast(u16)  value
            case 32:  (^u32) (ptr)^ = cast(u32)  value
            case 64:  (^u64) (ptr)^ = cast(u64)  value
            case 128: (^u128)(ptr)^ =            value
            }
        }

    case:
        fmt.panicf("Unsupported base data type: %v", specific_type_info)
    }

    return true
}


// Stolen from `<odin-root>/core/flags/internal_rtti.odin` because it is private
@(optimization_mode="favor_size")
@(private)
set_unbounded_integer_by_type :: proc(ptr: rawptr, value: $T, data_type: typeid) where intrinsics.type_is_integer(T) {
    switch data_type {
    case i8:      (^i8)     (ptr)^ = cast(i8)      value
    case i16:     (^i16)    (ptr)^ = cast(i16)     value
    case i32:     (^i32)    (ptr)^ = cast(i32)     value
    case i64:     (^i64)    (ptr)^ = cast(i64)     value
    case i128:    (^i128)   (ptr)^ = cast(i128)    value

    case int:     (^int)    (ptr)^ = cast(int)     value

    case i16le:   (^i16le)  (ptr)^ = cast(i16le)   value
    case i32le:   (^i32le)  (ptr)^ = cast(i32le)   value
    case i64le:   (^i64le)  (ptr)^ = cast(i64le)   value
    case i128le:  (^i128le) (ptr)^ = cast(i128le)  value

    case i16be:   (^i16be)  (ptr)^ = cast(i16be)   value
    case i32be:   (^i32be)  (ptr)^ = cast(i32be)   value
    case i64be:   (^i64be)  (ptr)^ = cast(i64be)   value
    case i128be:  (^i128be) (ptr)^ = cast(i128be)  value

    case u8:      (^u8)     (ptr)^ = cast(u8)      value
    case u16:     (^u16)    (ptr)^ = cast(u16)     value
    case u32:     (^u32)    (ptr)^ = cast(u32)     value
    case u64:     (^u64)    (ptr)^ = cast(u64)     value
    case u128:    (^u128)   (ptr)^ = cast(u128)    value

    case uint:    (^uint)   (ptr)^ = cast(uint)    value
    case uintptr: (^uintptr)(ptr)^ = cast(uintptr) value

    case u16le:   (^u16le)  (ptr)^ = cast(u16le)   value
    case u32le:   (^u32le)  (ptr)^ = cast(u32le)   value
    case u64le:   (^u64le)  (ptr)^ = cast(u64le)   value
    case u128le:  (^u128le) (ptr)^ = cast(u128le)  value

    case u16be:   (^u16be)  (ptr)^ = cast(u16be)   value
    case u32be:   (^u32be)  (ptr)^ = cast(u32be)   value
    case u64be:   (^u64be)  (ptr)^ = cast(u64be)   value
    case u128be:  (^u128be) (ptr)^ = cast(u128be)  value

    case rune:    (^rune)   (ptr)^ = cast(rune)    value

    case:
        fmt.panicf("Unsupported integer backing type: %v", data_type)
    }
}

import "base:intrinsics"
import "base:runtime"

import "core:fmt"
import "core:log"
import "core:strings"
import "core:strconv"
import "core:unicode/utf8"
import "core:text/scanner"
import "core:reflect"

//! Built-in functions for Ivy.
//! TODO(gtr): wayyyy too much of this is being done in Rust. Eventually, we want to write as
//! much of the standard library + built-in functions in ivy. For now, we'll
//! label this as tech-debt and move on. A proper refactor *will* be done.

use std::cmp::Ordering;
use std::fs;
use std::io::{self, Write};
use std::path::Path;
use std::rc::Rc;

use rand::Rng;

use crate::error::{EvalError, EvalResult};
use crate::value::{vec_to_list, CtorInfo, Value};
use ivy_utils::{Builtin, Span};

pub fn call(builtin: Builtin, args: &[Value], span: Span, prelude: &PreludeCtors) -> EvalResult<Value> {
    match builtin {
        Builtin::Panic => Err(EvalError::Panic {
            message: args[0].to_string(),
            span,
        }),
        Builtin::Todo => Err(EvalError::Todo {
            message: args[0].to_string(),
            span,
        }),
        Builtin::Print => builtin_print(args),
        Builtin::Println => builtin_println(args),
        Builtin::IntToString => builtin_int_to_string(args),
        Builtin::CharToString => match &args[0] {
            Value::Char(c) => Ok(Value::String(c.to_string())),
            v => Err(EvalError::IllTyped {
                expected: "Char".to_string(),
                found: v.type_name(),
                span: Span::default(),
            }),
        },
        Builtin::IntEq => match (&args[0], &args[1]) {
            (Value::Int(a), Value::Int(b)) => Ok(Value::Bool(a == b)),
            _ => Err(EvalError::IllTyped {
                expected: "Int, Int".to_string(),
                found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
                span: Span::default(),
            }),
        },
        Builtin::FloatEq => match (&args[0], &args[1]) {
            (Value::Float(a), Value::Float(b)) => Ok(Value::Bool(a == b)),
            _ => Err(EvalError::IllTyped {
                expected: "Float, Float".to_string(),
                found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
                span: Span::default(),
            }),
        },
        Builtin::StrEq => match (&args[0], &args[1]) {
            (Value::String(a), Value::String(b)) => Ok(Value::Bool(a == b)),
            _ => Err(EvalError::IllTyped {
                expected: "String, String".to_string(),
                found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
                span: Span::default(),
            }),
        },
        Builtin::IntCompare => match (&args[0], &args[1]) {
            (Value::Int(a), Value::Int(b)) => ordering_value(prelude, a.cmp(b)),
            _ => Err(EvalError::IllTyped {
                expected: "Int, Int".to_string(),
                found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
                span: Span::default(),
            }),
        },
        Builtin::FloatCompare => match (&args[0], &args[1]) {
            (Value::Float(a), Value::Float(b)) => ordering_value(
                prelude,
                if a < b {
                    Ordering::Less
                } else if a > b {
                    Ordering::Greater
                } else {
                    Ordering::Equal
                },
            ),
            _ => Err(EvalError::IllTyped {
                expected: "Float, Float".to_string(),
                found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
                span: Span::default(),
            }),
        },
        Builtin::StrCompare => match (&args[0], &args[1]) {
            (Value::String(a), Value::String(b)) => ordering_value(prelude, a.cmp(b)),
            _ => Err(EvalError::IllTyped {
                expected: "String, String".to_string(),
                found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
                span: Span::default(),
            }),
        },
        Builtin::ReadLine => builtin_read_line(args),
        Builtin::ReadInt => builtin_read_int(args),
        Builtin::Show => builtin_show(args),
        Builtin::FloatFromInt => builtin_float_from_int(args),
        Builtin::FloatToInt => builtin_float_to_int(args),
        Builtin::FloatToString => builtin_float_to_string(args),
        Builtin::StringToInt => builtin_string_to_int(args),
        Builtin::StringToFloat => builtin_string_to_float(args),
        Builtin::TryStringToInt => builtin_try_string_to_int(args, prelude),
        Builtin::TryStringToFloat => builtin_try_string_to_float(args, prelude),
        Builtin::Abs => builtin_abs(args),
        Builtin::Pow => builtin_pow(args),
        Builtin::Sqrt => builtin_sqrt(args),
        Builtin::Sin => builtin_sin(args),
        Builtin::Cos => builtin_cos(args),
        Builtin::Tan => builtin_tan(args),
        Builtin::Floor => builtin_floor(args),
        Builtin::Ceil => builtin_ceil(args),
        Builtin::Round => builtin_round(args),
        Builtin::Random => builtin_random(args),
        Builtin::StrLength => builtin_str_length(args),
        Builtin::StrTrim => builtin_str_trim(args),
        Builtin::StrContains => builtin_str_contains(args),
        Builtin::StrSubstring => builtin_str_substring(args),
        Builtin::StrSplit => builtin_str_split(args),
        Builtin::StrToUpper => builtin_str_to_upper(args),
        Builtin::StrToLower => builtin_str_to_lower(args),
        Builtin::StrStartsWith => builtin_str_starts_with(args),
        Builtin::StrEndsWith => builtin_str_ends_with(args),
        Builtin::StrReplace => builtin_str_replace(args),
        Builtin::StrChars => builtin_str_chars(args),
        Builtin::CharIsDigit => builtin_char_is_digit(args),
        Builtin::CharIsAlpha => builtin_char_is_alpha(args),
        Builtin::CharIsWhitespace => builtin_char_is_whitespace(args),
        Builtin::CharToInt => builtin_char_to_int(args),
        Builtin::IntToChar => builtin_int_to_char(args),
        Builtin::ReadFile => builtin_read_file(args),
        Builtin::WriteFile => builtin_write_file(args),
        Builtin::AppendFile => builtin_append_file(args),
        Builtin::FileExists => builtin_file_exists(args),
    }
}

// ============================================================================
// Output and input
// ============================================================================

fn builtin_print(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => print!("{}", s),
        v => print!("{}", v),
    }
    io::stdout().flush().ok();
    Ok(Value::Unit)
}

fn builtin_println(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => println!("{}", s),
        v => println!("{}", v),
    }
    Ok(Value::Unit)
}

fn builtin_show(args: &[Value]) -> EvalResult<Value> {
    Ok(Value::String(format!("{}", args[0])))
}

fn builtin_read_line(_args: &[Value]) -> EvalResult<Value> {
    let mut input = String::new();
    io::stdin().read_line(&mut input).ok();
    Ok(Value::String(input.trim_end().to_string()))
}

fn builtin_read_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(prompt) => {
            print!("{}", prompt);
            io::stdout().flush().ok();
            let mut input = String::new();
            io::stdin().read_line(&mut input).ok();
            match input.trim().parse::<i64>() {
                Ok(n) => Ok(Value::Int(n)),
                Err(_) => Ok(Value::Int(0)),
            }
        }
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

// ============================================================================
// Type conversion intrinsics
// ============================================================================

fn builtin_int_to_string(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::String(n.to_string())),
        v => Err(EvalError::IllTyped {
            expected: "Int".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_float_from_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Float(*n as f64)),
        v => Err(EvalError::IllTyped {
            expected: "Int".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_float_to_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Float(f) => Ok(Value::Int(*f as i64)),
        v => Err(EvalError::IllTyped {
            expected: "Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_float_to_string(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Float(f) => Ok(Value::String(f.to_string())),
        v => Err(EvalError::IllTyped {
            expected: "Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_string_to_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => match s.trim().parse::<i64>() {
            Ok(n) => Ok(Value::Int(n)),
            Err(_) => Err(EvalError::ValueError {
                message: format!("cannot parse '{}' as Int", s),
                span: Span::default(),
            }),
        },
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_string_to_float(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => match s.trim().parse::<f64>() {
            Ok(f) => Ok(Value::Float(f)),
            Err(_) => Err(EvalError::ValueError {
                message: format!("cannot parse '{}' as Float", s),
                span: Span::default(),
            }),
        },
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_try_string_to_int(args: &[Value], prelude: &PreludeCtors) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => match s.trim().parse::<i64>() {
            Ok(n) => construct(prelude.some.as_ref(), vec![Value::Int(n)]),
            Err(_) => construct(prelude.none.as_ref(), vec![]),
        },
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_try_string_to_float(args: &[Value], prelude: &PreludeCtors) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => match s.trim().parse::<f64>() {
            Ok(f) => construct(prelude.some.as_ref(), vec![Value::Float(f)]),
            Err(_) => construct(prelude.none.as_ref(), vec![]),
        },
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

// ============================================================================
// Math intrinsics (wrapped by lib/Math.ivy)
// ============================================================================

fn builtin_abs(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Int(n.abs())),
        Value::Float(f) => Ok(Value::Float(f.abs())),
        v => Err(EvalError::IllTyped {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_pow(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::Int(base), Value::Int(exp)) if *exp >= 0 => Ok(Value::Int(base.pow(*exp as u32))),
        (Value::Int(base), Value::Int(exp)) => Ok(Value::Float((*base as f64).powf(*exp as f64))),
        (Value::Float(base), Value::Float(exp)) => Ok(Value::Float(base.powf(*exp))),
        (Value::Int(base), Value::Float(exp)) => Ok(Value::Float((*base as f64).powf(*exp))),
        (Value::Float(base), Value::Int(exp)) => Ok(Value::Float(base.powf(*exp as f64))),
        _ => Err(EvalError::IllTyped {
            expected: "Int or Float".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_sqrt(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Float((*n as f64).sqrt())),
        Value::Float(f) => Ok(Value::Float(f.sqrt())),
        v => Err(EvalError::IllTyped {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_sin(args: &[Value]) -> EvalResult<Value> {
    Ok(Value::Float(as_f64(&args[0])?.sin()))
}

fn builtin_cos(args: &[Value]) -> EvalResult<Value> {
    Ok(Value::Float(as_f64(&args[0])?.cos()))
}

fn builtin_tan(args: &[Value]) -> EvalResult<Value> {
    Ok(Value::Float(as_f64(&args[0])?.tan()))
}

fn builtin_floor(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Int(*n)),
        Value::Float(f) => Ok(Value::Int(f.floor() as i64)),
        v => Err(EvalError::IllTyped {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_ceil(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Int(*n)),
        Value::Float(f) => Ok(Value::Int(f.ceil() as i64)),
        v => Err(EvalError::IllTyped {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_round(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Int(*n)),
        Value::Float(f) => Ok(Value::Int(f.round() as i64)),
        v => Err(EvalError::IllTyped {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_random(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::Int(min), Value::Int(max)) => {
            if min > max {
                return Err(EvalError::ValueError {
                    message: format!("random range is empty: {}..={}", min, max),
                    span: Span::default(),
                });
            }
            let mut rng = rand::thread_rng();
            Ok(Value::Int(rng.gen_range(*min..=*max)))
        }
        _ => Err(EvalError::IllTyped {
            expected: "Int, Int".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

// ============================================================================
// String intrinsics (wrapped by lib/String.ivy)
// ============================================================================

fn builtin_str_length(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::Int(s.chars().count() as i64)),
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_trim(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::String(s.trim().to_string())),
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_contains(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(haystack), Value::String(needle)) => Ok(Value::Bool(haystack.contains(needle.as_str()))),
        _ => Err(EvalError::IllTyped {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_str_substring(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1], &args[2]) {
        (Value::String(s), Value::Int(start), Value::Int(end)) => {
            let (Ok(start), Ok(end)) = (usize::try_from(*start), usize::try_from(*end)) else {
                return Ok(Value::String(String::new()));
            };
            let char_len = s.chars().count();
            if start > char_len || end > char_len || start > end {
                Ok(Value::String(String::new()))
            } else {
                Ok(Value::String(s.chars().skip(start).take(end - start).collect()))
            }
        }
        _ => Err(EvalError::IllTyped {
            expected: "String, Int, Int".to_string(),
            found: format!(
                "{}, {}, {}",
                args[0].type_name(),
                args[1].type_name(),
                args[2].type_name()
            ),
            span: Span::default(),
        }),
    }
}

fn builtin_str_split(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(s), Value::String(delimiter)) => {
            let parts: Vec<Value> = s
                .split(delimiter.as_str())
                .map(|p| Value::String(p.to_string()))
                .collect();
            Ok(vec_to_list(parts))
        }
        _ => Err(EvalError::IllTyped {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_str_to_upper(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::String(s.to_uppercase())),
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_to_lower(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::String(s.to_lowercase())),
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_starts_with(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(s), Value::String(prefix)) => Ok(Value::Bool(s.starts_with(prefix.as_str()))),
        _ => Err(EvalError::IllTyped {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_str_ends_with(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(s), Value::String(suffix)) => Ok(Value::Bool(s.ends_with(suffix.as_str()))),
        _ => Err(EvalError::IllTyped {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_str_replace(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1], &args[2]) {
        (Value::String(s), Value::String(from), Value::String(to)) => {
            Ok(Value::String(s.replace(from.as_str(), to.as_str())))
        }
        _ => Err(EvalError::IllTyped {
            expected: "String, String, String".to_string(),
            found: format!(
                "{}, {}, {}",
                args[0].type_name(),
                args[1].type_name(),
                args[2].type_name()
            ),
            span: Span::default(),
        }),
    }
}

fn builtin_str_chars(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(vec_to_list(s.chars().map(Value::Char).collect())),
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

// ============================================================================
// Char intrinsics
// ============================================================================

fn builtin_char_is_digit(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Bool(c.is_ascii_digit())),
        v => Err(EvalError::IllTyped {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_char_is_alpha(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Bool(c.is_alphabetic())),
        v => Err(EvalError::IllTyped {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_char_is_whitespace(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Bool(c.is_whitespace())),
        v => Err(EvalError::IllTyped {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_char_to_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Int(*c as i64)),
        v => Err(EvalError::IllTyped {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_int_to_char(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => match u32::try_from(*n).ok().and_then(char::from_u32) {
            Some(c) => Ok(Value::Char(c)),
            None => Err(EvalError::ValueError {
                message: format!("{} is not a valid Unicode code point", n),
                span: Span::default(),
            }),
        },
        v => Err(EvalError::IllTyped {
            expected: "Int".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

// ============================================================================
// File I/O intrinsics (wrapped by lib/File.ivy)
// ============================================================================

fn builtin_read_file(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(path) => match fs::read_to_string(path) {
            Ok(content) => Ok(Value::String(content)),
            Err(e) => Err(EvalError::FileError {
                message: format!("Failed to read file '{}': {}", path, e),
                span: Span::default(),
            }),
        },
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_write_file(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(path), Value::String(content)) => match fs::write(path, content) {
            Ok(_) => Ok(Value::Unit),
            Err(e) => Err(EvalError::FileError {
                message: format!("Failed to write file '{}': {}", path, e),
                span: Span::default(),
            }),
        },
        _ => Err(EvalError::IllTyped {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_append_file(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(path), Value::String(content)) => {
            use std::fs::OpenOptions;
            use std::io::Write as IoWrite;

            match OpenOptions::new().create(true).append(true).open(path) {
                Ok(mut file) => match file.write_all(content.as_bytes()) {
                    Ok(_) => Ok(Value::Unit),
                    Err(e) => Err(EvalError::FileError {
                        message: format!("Failed to append to file '{}': {}", path, e),
                        span: Span::default(),
                    }),
                },
                Err(e) => Err(EvalError::FileError {
                    message: format!("Failed to open file '{}': {}", path, e),
                    span: Span::default(),
                }),
            }
        }
        _ => Err(EvalError::IllTyped {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_file_exists(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(path) => Ok(Value::Bool(Path::new(path).exists())),
        v => Err(EvalError::IllTyped {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

// ============================================================================
// Prelude constructors and shared helpers
// ============================================================================

const SOME: &str = "Some";
const NONE: &str = "None";
const LESS: &str = "Less";
pub const EQUAL: &str = "Equal";
const GREATER: &str = "Greater";

/// The prelude's constructors that builtins return
#[derive(Default)]
pub struct PreludeCtors {
    some: Option<Rc<CtorInfo>>,
    none: Option<Rc<CtorInfo>>,
    less: Option<Rc<CtorInfo>>,
    equal: Option<Rc<CtorInfo>>,
    greater: Option<Rc<CtorInfo>>,
}

impl PreludeCtors {
    pub fn find(mut ctor: impl FnMut(&str) -> Option<Rc<CtorInfo>>) -> Self {
        PreludeCtors {
            some: ctor(SOME),
            none: ctor(NONE),
            less: ctor(LESS),
            equal: ctor(EQUAL),
            greater: ctor(GREATER),
        }
    }
}

/// Builds a prelude constructor; without the prelude the checker leaves out every builtin that returns one
fn construct(ctor: Option<&Rc<CtorInfo>>, fields: Vec<Value>) -> EvalResult<Value> {
    let ctor = ctor.ok_or_else(|| EvalError::ValueError {
        message: "this builtin needs the prelude".to_string(),
        span: Span::default(),
    })?;
    Ok(Value::Variant {
        ctor: ctor.clone(),
        fields,
    })
}

fn ordering_value(prelude: &PreludeCtors, ordering: Ordering) -> EvalResult<Value> {
    let ctor = match ordering {
        Ordering::Less => &prelude.less,
        Ordering::Equal => &prelude.equal,
        Ordering::Greater => &prelude.greater,
    };
    construct(ctor.as_ref(), vec![])
}

fn as_f64(v: &Value) -> EvalResult<f64> {
    match v {
        Value::Int(n) => Ok(*n as f64),
        Value::Float(f) => Ok(*f),
        v => Err(EvalError::IllTyped {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

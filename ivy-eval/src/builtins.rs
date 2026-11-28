//! Built-in functions for Ivy.
//! TODO(gtr): wayyyy too much of this is being done in Rust. Eventually, we want to write as
//! much of the standard library + built-in functions in ivy. For now, we'll
//! label this as tech-debt and move on. A proper refactor *will* be done.

use std::cmp::Ordering;
use std::fs;
use std::io::{self, Write};
use std::path::Path;

use crate::error::{EvalError, EvalResult};
use crate::value::{vec_to_list, BuiltinFn, Value};
use ivy_syntax::Span;
use rand::Rng;

pub static BUILTIN_PRINT: BuiltinFn = BuiltinFn {
    name: "__print",
    arity: 1,
    func: builtin_print,
};

pub static BUILTIN_PRINTLN: BuiltinFn = BuiltinFn {
    name: "__println",
    arity: 1,
    func: builtin_println,
};

pub static BUILTIN_INT_TO_STRING: BuiltinFn = BuiltinFn {
    name: "__intToString",
    arity: 1,
    func: builtin_int_to_string,
};

pub static BUILTIN_CHAR_TO_STRING: BuiltinFn = BuiltinFn {
    name: "__charToString",
    arity: 1,
    func: |args| match &args[0] {
        Value::Char(c) => Ok(Value::String(c.to_string())),
        v => Err(EvalError::TypeError {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    },
};

pub static BUILTIN_INT_EQ: BuiltinFn = BuiltinFn {
    name: "__intEq",
    arity: 2,
    func: |args| match (&args[0], &args[1]) {
        (Value::Int(a), Value::Int(b)) => Ok(Value::Bool(a == b)),
        _ => Err(EvalError::TypeError {
            expected: "Int, Int".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    },
};

pub static BUILTIN_FLOAT_EQ: BuiltinFn = BuiltinFn {
    name: "__floatEq",
    arity: 2,
    func: |args| match (&args[0], &args[1]) {
        (Value::Float(a), Value::Float(b)) => Ok(Value::Bool(a == b)),
        _ => Err(EvalError::TypeError {
            expected: "Float, Float".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    },
};

pub static BUILTIN_STR_EQ: BuiltinFn = BuiltinFn {
    name: "__strEq",
    arity: 2,
    func: |args| match (&args[0], &args[1]) {
        (Value::String(a), Value::String(b)) => Ok(Value::Bool(a == b)),
        _ => Err(EvalError::TypeError {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    },
};

fn ordering_value(name: &str) -> Value {
    Value::Constructor {
        type_name: "Ordering".to_string(),
        variant: name.to_string(),
        fields: vec![],
    }
}

pub static BUILTIN_INT_COMPARE: BuiltinFn = BuiltinFn {
    name: "__intCompare",
    arity: 2,
    func: |args| match (&args[0], &args[1]) {
        (Value::Int(a), Value::Int(b)) => Ok(ordering_value(match a.cmp(b) {
            Ordering::Less => "Less",
            Ordering::Equal => "Equal",
            Ordering::Greater => "Greater",
        })),
        _ => Err(EvalError::TypeError {
            expected: "Int, Int".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    },
};

pub static BUILTIN_FLOAT_COMPARE: BuiltinFn = BuiltinFn {
    name: "__floatCompare",
    arity: 2,
    func: |args| match (&args[0], &args[1]) {
        (Value::Float(a), Value::Float(b)) => Ok(ordering_value(if a < b {
            "Less"
        } else if a > b {
            "Greater"
        } else {
            "Equal"
        })),
        _ => Err(EvalError::TypeError {
            expected: "Float, Float".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    },
};

pub static BUILTIN_STR_COMPARE: BuiltinFn = BuiltinFn {
    name: "__strCompare",
    arity: 2,
    func: |args| match (&args[0], &args[1]) {
        (Value::String(a), Value::String(b)) => Ok(ordering_value(match a.cmp(b) {
            Ordering::Less => "Less",
            Ordering::Equal => "Equal",
            Ordering::Greater => "Greater",
        })),
        _ => Err(EvalError::TypeError {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    },
};

pub static BUILTIN_READ_LINE: BuiltinFn = BuiltinFn {
    name: "__readLine",
    arity: 0,
    func: builtin_read_line,
};

pub static BUILTIN_READ_INT: BuiltinFn = BuiltinFn {
    name: "__readInt",
    arity: 1,
    func: builtin_read_int,
};

pub static BUILTIN_SHOW: BuiltinFn = BuiltinFn {
    name: "show",
    arity: 1,
    func: builtin_show,
};

// ============================================================================
// Type conversion intrinsics
// ============================================================================

pub static BUILTIN_FLOAT_FROM_INT: BuiltinFn = BuiltinFn {
    name: "__floatFromInt",
    arity: 1,
    func: builtin_float_from_int,
};

pub static BUILTIN_FLOAT_TO_INT: BuiltinFn = BuiltinFn {
    name: "__floatToInt",
    arity: 1,
    func: builtin_float_to_int,
};

pub static BUILTIN_FLOAT_TO_STRING: BuiltinFn = BuiltinFn {
    name: "__floatToString",
    arity: 1,
    func: builtin_float_to_string,
};

pub static BUILTIN_STRING_TO_INT: BuiltinFn = BuiltinFn {
    name: "__stringToInt",
    arity: 1,
    func: builtin_string_to_int,
};

pub static BUILTIN_STRING_TO_FLOAT: BuiltinFn = BuiltinFn {
    name: "__stringToFloat",
    arity: 1,
    func: builtin_string_to_float,
};

pub static BUILTIN_TRY_STRING_TO_INT: BuiltinFn = BuiltinFn {
    name: "__tryStringToInt",
    arity: 1,
    func: builtin_try_string_to_int,
};

pub static BUILTIN_TRY_STRING_TO_FLOAT: BuiltinFn = BuiltinFn {
    name: "__tryStringToFloat",
    arity: 1,
    func: builtin_try_string_to_float,
};

fn builtin_float_from_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Float(*n as f64)),
        v => Err(EvalError::TypeError {
            expected: "Int".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_float_to_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Float(f) => Ok(Value::Int(*f as i64)),
        v => Err(EvalError::TypeError {
            expected: "Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_float_to_string(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Float(f) => Ok(Value::String(f.to_string())),
        v => Err(EvalError::TypeError {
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
        v => Err(EvalError::TypeError {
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
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn option_none() -> Value {
    Value::Constructor {
        type_name: "Option".to_string(),
        variant: "None".to_string(),
        fields: vec![],
    }
}

fn option_some(value: Value) -> Value {
    Value::Constructor {
        type_name: "Option".to_string(),
        variant: "Some".to_string(),
        fields: vec![value],
    }
}

fn builtin_try_string_to_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => match s.trim().parse::<i64>() {
            Ok(n) => Ok(option_some(Value::Int(n))),
            Err(_) => Ok(option_none()),
        },
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_try_string_to_float(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => match s.trim().parse::<f64>() {
            Ok(f) => Ok(option_some(Value::Float(f))),
            Err(_) => Ok(option_none()),
        },
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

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

fn builtin_int_to_string(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::String(n.to_string())),
        v => Err(EvalError::TypeError {
            expected: "Int".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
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
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_show(args: &[Value]) -> EvalResult<Value> {
    Ok(Value::String(format!("{}", args[0])))
}

// ============================================================================
// Math intrinsics (wrapped by lib/Math.ivy)
// ============================================================================

pub static BUILTIN_ABS: BuiltinFn = BuiltinFn {
    name: "__abs",
    arity: 1,
    func: builtin_abs,
};

pub static BUILTIN_MIN: BuiltinFn = BuiltinFn {
    name: "__min",
    arity: 2,
    func: builtin_min,
};

pub static BUILTIN_MAX: BuiltinFn = BuiltinFn {
    name: "__max",
    arity: 2,
    func: builtin_max,
};

pub static BUILTIN_POW: BuiltinFn = BuiltinFn {
    name: "__pow",
    arity: 2,
    func: builtin_pow,
};

pub static BUILTIN_SQRT: BuiltinFn = BuiltinFn {
    name: "__sqrt",
    arity: 1,
    func: builtin_sqrt,
};

pub static BUILTIN_SIN: BuiltinFn = BuiltinFn {
    name: "__sin",
    arity: 1,
    func: builtin_sin,
};

pub static BUILTIN_COS: BuiltinFn = BuiltinFn {
    name: "__cos",
    arity: 1,
    func: builtin_cos,
};

pub static BUILTIN_TAN: BuiltinFn = BuiltinFn {
    name: "__tan",
    arity: 1,
    func: builtin_tan,
};

pub static BUILTIN_FLOOR: BuiltinFn = BuiltinFn {
    name: "__floor",
    arity: 1,
    func: builtin_floor,
};

pub static BUILTIN_CEIL: BuiltinFn = BuiltinFn {
    name: "__ceil",
    arity: 1,
    func: builtin_ceil,
};

pub static BUILTIN_ROUND: BuiltinFn = BuiltinFn {
    name: "__round",
    arity: 1,
    func: builtin_round,
};

pub static BUILTIN_RANDOM: BuiltinFn = BuiltinFn {
    name: "__random",
    arity: 2,
    func: builtin_random,
};

fn builtin_abs(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Int(n) => Ok(Value::Int(n.abs())),
        Value::Float(f) => Ok(Value::Float(f.abs())),
        v => Err(EvalError::TypeError {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_min(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::Int(a), Value::Int(b)) => Ok(Value::Int(*a.min(b))),
        (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a.min(*b))),
        (Value::Int(a), Value::Float(b)) => Ok(Value::Float((*a as f64).min(*b))),
        (Value::Float(a), Value::Int(b)) => Ok(Value::Float(a.min(*b as f64))),
        _ => Err(EvalError::TypeError {
            expected: "Int or Float".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_max(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::Int(a), Value::Int(b)) => Ok(Value::Int(*a.max(b))),
        (Value::Float(a), Value::Float(b)) => Ok(Value::Float(a.max(*b))),
        (Value::Int(a), Value::Float(b)) => Ok(Value::Float((*a as f64).max(*b))),
        (Value::Float(a), Value::Int(b)) => Ok(Value::Float(a.max(*b as f64))),
        _ => Err(EvalError::TypeError {
            expected: "Int or Float".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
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
        _ => Err(EvalError::TypeError {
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
        v => Err(EvalError::TypeError {
            expected: "Int or Float".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn as_f64(v: &Value) -> EvalResult<f64> {
    match v {
        Value::Int(n) => Ok(*n as f64),
        Value::Float(f) => Ok(*f),
        v => Err(EvalError::TypeError {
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
        v => Err(EvalError::TypeError {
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
        v => Err(EvalError::TypeError {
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
        v => Err(EvalError::TypeError {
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
        _ => Err(EvalError::TypeError {
            expected: "Int, Int".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

// ============================================================================
// String intrinsics (wrapped by lib/String.ivy)
// ============================================================================

pub static BUILTIN_STR_LENGTH: BuiltinFn = BuiltinFn {
    name: "__strLength",
    arity: 1,
    func: builtin_str_length,
};

pub static BUILTIN_STR_TRIM: BuiltinFn = BuiltinFn {
    name: "__strTrim",
    arity: 1,
    func: builtin_str_trim,
};

pub static BUILTIN_STR_CONTAINS: BuiltinFn = BuiltinFn {
    name: "__strContains",
    arity: 2,
    func: builtin_str_contains,
};

pub static BUILTIN_STR_SUBSTRING: BuiltinFn = BuiltinFn {
    name: "__strSubstring",
    arity: 3,
    func: builtin_str_substring,
};

pub static BUILTIN_STR_SPLIT: BuiltinFn = BuiltinFn {
    name: "__strSplit",
    arity: 2,
    func: builtin_str_split,
};

pub static BUILTIN_STR_TO_UPPER: BuiltinFn = BuiltinFn {
    name: "__strToUpper",
    arity: 1,
    func: builtin_str_to_upper,
};

pub static BUILTIN_STR_TO_LOWER: BuiltinFn = BuiltinFn {
    name: "__strToLower",
    arity: 1,
    func: builtin_str_to_lower,
};

pub static BUILTIN_STR_STARTS_WITH: BuiltinFn = BuiltinFn {
    name: "__strStartsWith",
    arity: 2,
    func: builtin_str_starts_with,
};

pub static BUILTIN_STR_ENDS_WITH: BuiltinFn = BuiltinFn {
    name: "__strEndsWith",
    arity: 2,
    func: builtin_str_ends_with,
};

pub static BUILTIN_STR_REPLACE: BuiltinFn = BuiltinFn {
    name: "__strReplace",
    arity: 3,
    func: builtin_str_replace,
};

pub static BUILTIN_STR_CHARS: BuiltinFn = BuiltinFn {
    name: "__strChars",
    arity: 1,
    func: builtin_str_chars,
};

pub static BUILTIN_CHAR_IS_DIGIT: BuiltinFn = BuiltinFn {
    name: "__charIsDigit",
    arity: 1,
    func: builtin_char_is_digit,
};

pub static BUILTIN_CHAR_IS_ALPHA: BuiltinFn = BuiltinFn {
    name: "__charIsAlpha",
    arity: 1,
    func: builtin_char_is_alpha,
};

pub static BUILTIN_CHAR_IS_WHITESPACE: BuiltinFn = BuiltinFn {
    name: "__charIsWhitespace",
    arity: 1,
    func: builtin_char_is_whitespace,
};

pub static BUILTIN_CHAR_TO_INT: BuiltinFn = BuiltinFn {
    name: "__charToInt",
    arity: 1,
    func: builtin_char_to_int,
};

pub static BUILTIN_INT_TO_CHAR: BuiltinFn = BuiltinFn {
    name: "__intToChar",
    arity: 1,
    func: builtin_int_to_char,
};

fn builtin_str_chars(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(vec_to_list(s.chars().map(Value::Char).collect())),
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_char_is_digit(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Bool(c.is_ascii_digit())),
        v => Err(EvalError::TypeError {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_char_is_alpha(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Bool(c.is_alphabetic())),
        v => Err(EvalError::TypeError {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_char_is_whitespace(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Bool(c.is_whitespace())),
        v => Err(EvalError::TypeError {
            expected: "Char".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_char_to_int(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::Char(c) => Ok(Value::Int(*c as i64)),
        v => Err(EvalError::TypeError {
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
        v => Err(EvalError::TypeError {
            expected: "Int".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_length(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::Int(s.chars().count() as i64)),
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_trim(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::String(s.trim().to_string())),
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_contains(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(haystack), Value::String(needle)) => Ok(Value::Bool(haystack.contains(needle.as_str()))),
        _ => Err(EvalError::TypeError {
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
        _ => Err(EvalError::TypeError {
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
        _ => Err(EvalError::TypeError {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_str_to_upper(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::String(s.to_uppercase())),
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_to_lower(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(s) => Ok(Value::String(s.to_lowercase())),
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

fn builtin_str_starts_with(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(s), Value::String(prefix)) => Ok(Value::Bool(s.starts_with(prefix.as_str()))),
        _ => Err(EvalError::TypeError {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_str_ends_with(args: &[Value]) -> EvalResult<Value> {
    match (&args[0], &args[1]) {
        (Value::String(s), Value::String(suffix)) => Ok(Value::Bool(s.ends_with(suffix.as_str()))),
        _ => Err(EvalError::TypeError {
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
        _ => Err(EvalError::TypeError {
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

// ============================================================================
// File I/O intrinsics (wrapped by lib/File.ivy)
// ============================================================================

pub static BUILTIN_READ_FILE: BuiltinFn = BuiltinFn {
    name: "__readFile",
    arity: 1,
    func: builtin_read_file,
};

pub static BUILTIN_WRITE_FILE: BuiltinFn = BuiltinFn {
    name: "__writeFile",
    arity: 2,
    func: builtin_write_file,
};

pub static BUILTIN_APPEND_FILE: BuiltinFn = BuiltinFn {
    name: "__appendFile",
    arity: 2,
    func: builtin_append_file,
};

pub static BUILTIN_FILE_EXISTS: BuiltinFn = BuiltinFn {
    name: "__fileExists",
    arity: 1,
    func: builtin_file_exists,
};

fn builtin_read_file(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(path) => match fs::read_to_string(path) {
            Ok(content) => Ok(Value::String(content)),
            Err(e) => Err(EvalError::ModuleError {
                message: format!("Failed to read file '{}': {}", path, e),
                span: Span::default(),
            }),
        },
        v => Err(EvalError::TypeError {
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
            Err(e) => Err(EvalError::ModuleError {
                message: format!("Failed to write file '{}': {}", path, e),
                span: Span::default(),
            }),
        },
        _ => Err(EvalError::TypeError {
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
                    Err(e) => Err(EvalError::ModuleError {
                        message: format!("Failed to append to file '{}': {}", path, e),
                        span: Span::default(),
                    }),
                },
                Err(e) => Err(EvalError::ModuleError {
                    message: format!("Failed to open file '{}': {}", path, e),
                    span: Span::default(),
                }),
            }
        }
        _ => Err(EvalError::TypeError {
            expected: "String, String".to_string(),
            found: format!("{}, {}", args[0].type_name(), args[1].type_name()),
            span: Span::default(),
        }),
    }
}

fn builtin_file_exists(args: &[Value]) -> EvalResult<Value> {
    match &args[0] {
        Value::String(path) => Ok(Value::Bool(Path::new(path).exists())),
        v => Err(EvalError::TypeError {
            expected: "String".to_string(),
            found: v.type_name(),
            span: Span::default(),
        }),
    }
}

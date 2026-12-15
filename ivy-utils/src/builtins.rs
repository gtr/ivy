pub const SHOW_METHOD: &str = "show";
pub const SHOW_ALIAS: &str = "__show";
pub const SHOW_TRAIT: &str = "Show";
pub const EQ_TRAIT: &str = "Eq";
pub const EQ_METHOD: &str = "eq";
pub const ORD_TRAIT: &str = "Ord";
pub const ORD_METHOD: &str = "compare";
pub const STRUCTURAL_TUPLE_TRAITS: &[&str] = &[SHOW_TRAIT, EQ_TRAIT, ORD_TRAIT];

macro_rules! builtins {
    ($($variant:ident [$($name:expr),+] arity $arity:literal: $signature:literal;)*) => {
        #[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
        pub enum Builtin {
            $($variant),*
        }

        impl Builtin {
            pub const ALL: &'static [Builtin] = &[$(Builtin::$variant),*];
            pub fn names(self) -> &'static [&'static str] {
                match self {
                    $(Builtin::$variant => &[$($name),+]),*
                }
            }
            pub fn name(self) -> &'static str {
                self.names()[0]
            }
            pub fn arity(self) -> usize {
                match self {
                    $(Builtin::$variant => $arity),*
                }
            }
            pub fn signature(self) -> &'static str {
                match self {
                    $(Builtin::$variant => $signature),*
                }
            }
        }
    };
}

builtins! {
    Print [ "print" ] arity 1: "a -> ()";
    Println [ "println" ] arity 1: "a -> ()";
    Show [ SHOW_METHOD, SHOW_ALIAS ] arity 1: "a -> String";
    Panic [ "panic" ] arity 1: "String -> a";
    Todo [ "todo" ] arity 1: "String -> a";
    ReadLine [ "__readLine" ] arity 0: "() -> String";
    ReadInt [ "__readInt" ] arity 1: "String -> Int";

    IntToString [ "__intToString" ] arity 1: "Int -> String";
    CharToString [ "__charToString" ] arity 1: "Char -> String";
    FloatFromInt [ "__floatFromInt" ] arity 1: "Int -> Float";
    FloatToInt [ "__floatToInt" ] arity 1: "Float -> Int";
    FloatToString [ "__floatToString" ] arity 1: "Float -> String";
    StringToInt [ "__stringToInt" ] arity 1: "String -> Int";
    StringToFloat [ "__stringToFloat" ] arity 1: "String -> Float";
    TryStringToInt [ "__tryStringToInt" ] arity 1: "String -> Option<Int>";
    TryStringToFloat [ "__tryStringToFloat" ] arity 1: "String -> Option<Float>";

    IntEq [ "__intEq" ] arity 2: "(Int, Int) -> Bool";
    FloatEq [ "__floatEq" ] arity 2: "(Float, Float) -> Bool";
    StrEq [ "__strEq" ] arity 2: "(String, String) -> Bool";
    IntCompare [ "__intCompare" ] arity 2: "(Int, Int) -> Ordering";
    FloatCompare [ "__floatCompare" ] arity 2: "(Float, Float) -> Ordering";
    StrCompare [ "__strCompare" ] arity 2: "(String, String) -> Ordering";

    Abs [ "__abs" ] arity 1: "Int -> Int";
    Pow [ "__pow" ] arity 2: "(Float, Float) -> Float";
    Sqrt [ "__sqrt" ] arity 1: "Float -> Float";
    Sin [ "__sin" ] arity 1: "Float -> Float";
    Cos [ "__cos" ] arity 1: "Float -> Float";
    Tan [ "__tan" ] arity 1: "Float -> Float";
    Floor [ "__floor" ] arity 1: "Float -> Int";
    Ceil [ "__ceil" ] arity 1: "Float -> Int";
    Round [ "__round" ] arity 1: "Float -> Int";
    Random [ "__random" ] arity 2: "(Int, Int) -> Int";

    StrLength [ "__strLength" ] arity 1: "String -> Int";
    StrTrim [ "__strTrim" ] arity 1: "String -> String";
    StrContains [ "__strContains" ] arity 2: "(String, String) -> Bool";
    StrSubstring [ "__strSubstring" ] arity 3: "(String, Int, Int) -> String";
    StrSplit [ "__strSplit" ] arity 2: "(String, String) -> [String]";
    StrToUpper [ "__strToUpper" ] arity 1: "String -> String";
    StrToLower [ "__strToLower" ] arity 1: "String -> String";
    StrStartsWith [ "__strStartsWith" ] arity 2: "(String, String) -> Bool";
    StrEndsWith [ "__strEndsWith" ] arity 2: "(String, String) -> Bool";
    StrReplace [ "__strReplace" ] arity 3: "(String, String, String) -> String";
    StrChars [ "__strChars" ] arity 1: "String -> [Char]";

    CharIsDigit [ "__charIsDigit" ] arity 1: "Char -> Bool";
    CharIsAlpha [ "__charIsAlpha" ] arity 1: "Char -> Bool";
    CharIsWhitespace [ "__charIsWhitespace" ] arity 1: "Char -> Bool";
    CharToInt [ "__charToInt" ] arity 1: "Char -> Int";
    IntToChar [ "__intToChar" ] arity 1: "Int -> Char";

    ReadFile [ "__readFile" ] arity 1: "String -> String";
    WriteFile [ "__writeFile" ] arity 2: "(String, String) -> ()";
    AppendFile [ "__appendFile" ] arity 2: "(String, String) -> ()";
    FileExists [ "__fileExists" ] arity 1: "String -> Bool";
}

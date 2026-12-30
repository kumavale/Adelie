use super::{check, check_files};

fn check_main(stmts: &str, expect: &[&str]) {
    check(&format!("fn main() {{ {stmts} }}"), expect);
}

#[test]
fn not_found() {
    check(
        "use System::Texxt::StringBuilder; fn main() {}",
        &[
            "error[E0032]",
            "could not find `Texxt` in `System`",
            "test.ad:1:5\n",
        ],
    );
    check(
        "use System::Consol; fn main() {}",
        &["error[E0032]", "`System::Consol`"],
    );
    check_main(
        "System::Console::WriteLin(1);",
        &["error[E0014]", "`WriteLin`", "`Console`"],
    );
    check_main(
        "System::Random().Nxt();",
        &["error[E0014]", "`Nxt`", "`Random`"],
    );
    check_main("\"a\".foo();", &["error[E0014]", "`foo`", "`string`"]);
    check_main(
        "System::DayOfWeek::Monday.foo();",
        &["error[E0014]", "`foo`", "`DayOfWeek`"],
    );
    check_main("System::DayOfWeek::Foo;", &["error[E0007]", "`Foo`"]);
    check_main("System::Math::Pi;", &["error[E0007]", "`Pi`"]);
    check_main(
        "System::Random;",
        &["cannot use the constructor `Random` as a value"],
    );
    check_main(
        "let a: System::IO = 1;",
        &["expected type, found module `System::IO`"],
    );
    // 自分で書いたモジュールを優先する
    check(
        "mod System {} fn main() { System::Console::WriteLine(1); }",
        &["could not find `Console` in `System`"],
    );
}

#[test]
fn suggestion() {
    check_main(
        "Console::WriteLine(1);",
        &["help: consider importing it: `use System::Console;`"],
    );
    check_main(
        "let a: StringBuilder = 1;",
        &[
            "error[E0016]",
            "help: consider importing it: `use System::Text::StringBuilder;`",
        ],
    );
    check(
        "use System::Threading::*; use System::Timers::*; fn f(t: Timer) {} fn main() {}",
        &["`Timer` is ambiguous", "`use System::Threading::Timer;`"],
    );
}

#[test]
fn unsupported() {
    check(
        "use System::Span; fn main() {}",
        &["error[E0032]", "`Span<..>` can only be stored on the stack"],
    );
    check(
        "use System::*; fn f(a: Span<i32>) {} fn main() {}",
        &[
            "`Span<..>` can only be stored on the stack",
            "test.ad:1:24\n",
            "due to 1 previous error",
        ],
    );
    check(
        "use System::*; fn main() { ArgIterator(); }",
        &["`ArgIterator` can only be stored on the stack"],
    );
    check_main(
        "System::IO::Stream();",
        &["cannot create an instance of `Stream`"],
    );
    check_main(
        "System::Numerics::INumberBase::<i32>::get_One();",
        &[
            "`get_One` of",
            "it is a static abstract method",
            "test.ad:1:13\n",
        ],
    );
    check(
        "use System::Console::*; fn main() {}",
        &["`Console` is not a module or an enum"],
    );
    check(
        "impl System::Random { fn f() {} } fn main() {}",
        &["cannot write `impl` for `Random`", "test.ad:1:6\n"],
    );
}

#[test]
fn arguments() {
    check_main(
        "System::Threading::Thread::Sleep(\"a\");",
        &[
            "no overload of `Sleep` takes `(string)`",
            "help: available: `(i32)`, `(TimeSpan)`",
        ],
    );
    check_main(
        "System::Random().NextDouble(1);",
        &[
            "error[E0029]",
            "takes 0 arguments but 1 argument was supplied",
        ],
    );
    check_main(
        "let n: i32 = 5; System::TimeSpan::FromTicks(n);",
        &["error[E0012]", "test.ad:1:57\n"],
    );
    check_main(
        "let mut v = Vec::new(); v.push(\"a\"); System::String::Concat(v); v;",
        &["use of moved value: `v`"],
    );
}

#[test]
fn mutability() {
    let check_point = |stmts: &str, expect: &[&str]| {
        check(
            &format!("use System::Drawing::Point; fn main() {{ {stmts} }}"),
            expect,
        )
    };
    check_point(
        "let p = Point(1, 2); p.set_X(3);",
        &["error[E0030]", "`set_X`", "`p`"],
    );
    check_point(
        "let p = Point(1, 2); p.Offset(1, 1);",
        &["error[E0030]", "`Offset`", "`p`"],
    );
}

#[test]
fn readonly_field() {
    let check_entry = |stmts: &str, expect: &[&str]| {
        check(
            &format!(
                "use System::Reflection::PortableExecutable::DirectoryEntry;
fn main() {{ let mut d = DirectoryEntry(1, 2);
{stmts} }}"
            ),
            expect,
        );
    };
    for stmts in ["d.Size = 9;", "d.Size += 1;"] {
        let message = "cannot assign to field `Size`, as `d.Size` is a `readonly` field";
        check_entry(stmts, &["error[E0030]", message, "test.ad:3:1\n"]);
    }
    check_entry(
        "let r = &mut d; r.Size = 9;",
        &["error[E0030]", "is a `readonly` field", "test.ad:3:17\n"],
    );
    check_entry(
        "std::mem::replace(&mut d.Size, 9);",
        &[
            "error[E0030]",
            "cannot borrow `d.Size` as mutable, as `d.Size` is a `readonly` field",
            "test.ad:3:19\n",
        ],
    );
    check_entry(
        "match &mut d { DirectoryEntry { Size, .. } => *Size = 9 }",
        &["error[E0030]", "`Size` is a `&` reference"],
    );
}

#[test]
fn closure() {
    let add_handler = "System::AppDomain::get_CurrentDomain().add_ProcessExit";
    check_main(
        &format!("{add_handler}(|a| {{}});"),
        &["a closure for `EventHandler` must take `(Object, EventArgs)`"],
    );
    check_main(
        &format!("{add_handler}(|a: i32, b| {{}});"),
        &["a closure for `EventHandler` must take `(Object, EventArgs)`"],
    );
    check_main(
        "System::Threading::Thread(|a, b| {});",
        &[
            "no overload of `Thread` takes `(|_, _| ..)`",
            "`(ThreadStart)`",
        ],
    );
    check_main(
        "System::Threading::Thread::Sleep(|| {});",
        &["takes `(|| ..)`"],
    );
    check_main(
        "System::Threading::SpinWait::SpinUntil(|| 1);",
        &[
            "takes `(|| -> {integer})`",
            "help: available: `(fn() -> bool)`",
        ],
    );
    check_main(
        "let f = |a| {};",
        &[
            "type annotations needed for this closure",
            "help:",
            "test.ad:1:21\n",
        ],
    );
    check_main(
        "let f: System::Random = || {};",
        &["expected `Random`, found `fn()`"],
    );
    check_main("let a: i32 = || {};", &["expected `i32`, found `fn()`"]);
    check_main(
        "let f: fn() = || {}; let g: System::Threading::ThreadStart = f;",
        &["error[E0012]", "test.ad:1:38\n"],
    );
    check_main(
        "let f: fn() = || {}; System::Threading::Thread(f);",
        &["no overload of `Thread` takes `(fn())`"],
    );
    check_main(
        &format!("let f: fn(System::Object, System::EventArgs) = |a, b| {{}}; {add_handler}(f);"),
        &[
            "error[E0012]",
            "help: call it in a closure, such as `|x| f(x)`",
        ],
    );
    check_main(
        "let f: System::Func<i32> = || true;",
        &["error[E0012]", "test.ad:1:43\n"],
    );
    check_main(
        "let f: System::Comparison<i32> = |a| a;",
        &["a closure for `Comparison<i32>` must take `(i32, i32)`"],
    );
    check_main(
        "let f = || { let g = |a| {}; };",
        &["type annotations needed for this closure"],
    );
    // 外側と内側のクロージャの、両方のエラーを報告する
    check_main(
        "let f = || { let g = || { foo(); }; bar(); };",
        &["`foo`", "`bar`"],
    );
    check("fn f(a) {} fn main() {}", &["error[E0001]"]);
}

#[test]
fn generic_types() {
    let check_generic = |stmts: &str, expect: &[&str]| {
        check(
            &format!(
                "use System::Collections::Generic::*; use System::Threading::Tasks::Task; fn main() {{ {stmts} }}"
            ),
            expect,
        );
    };
    check_generic(
        "let d: Dictionary = Dictionary();",
        &["missing generics for `Dictionary`"],
    );
    check_generic(
        "let d: Dictionary<i32> = Dictionary();",
        &["`Dictionary` takes 2 generic arguments but 1 generic argument was supplied"],
    );
    check_generic(
        "Dictionary::<i32>();",
        &["`Dictionary` takes 2 generic arguments but 1 generic argument was supplied"],
    );
    check_generic(
        "let t: Task<i32, i32> = 1;",
        &["`Task` takes 0 or 1 generic arguments but 2 generic arguments were supplied"],
    );
    check_generic(
        "let d = Dictionary();",
        &["type annotations needed for `d`"],
    );
    check_generic(
        "Dictionary();",
        &[
            "type annotations needed for the generic arguments of `Dictionary`",
            "help:",
            "`Dictionary::<i32, i32>`",
        ],
    );
    check_generic(
        "let d = Dictionary::<string, i32>(); d.Add(1, 1);",
        &["error[E0012]", "test.ad:1:129\n"],
    );
    check_generic(
        "let d = Dictionary::<string, i32>(); d.Foo();",
        &["error[E0014]", "`Foo`", "`Dictionary<string, i32>`"],
    );
    check_generic(
        "let a = 1; let s = HashSet(); s.Add(&a);",
        &[
            "generic argument `T` of `HashSet`",
            "a reference cannot be stored",
        ],
    );
    check_generic(
        "System::Nullable::<string>(\"a\");",
        &["`string` as the generic argument `T` of `Nullable`: it must be a value type"],
    );
    check_generic(
        "System::Nullable(System::Nullable(5));",
        &["argument `T` of `Nullable`: it must be a value type that is not `Nullable`"],
    );
    check_generic(
        "System::Collections::<i32>::Hashtable();",
        &["`Collections` takes no generic arguments"],
    );
    check(
        "fn f(d: System::Nullable<&i32>) {} fn main() {}",
        &[
            "cannot use a reference as a generic argument of `Nullable`, because it is a .NET type",
            "test.ad:1:9\n",
        ],
    );
    let message = "cannot use a reference as a generic argument of `Dictionary`";
    check(
        "type D<T> = System::Collections::Generic::Dictionary<i32, T>; fn f(d: Option<D<&i32>>) {} fn main() {}",
        &[message, "test.ad:1:78\n"],
    );
    check_generic(
        "let a = 1; let mut d = System::Collections::Generic::Dictionary(); d.Add(1, &a);",
        &["a reference cannot be stored in a .NET object"],
    );
    check(
        "impl System::Nullable<i32> { fn f() {} } fn main() {}",
        &["cannot write `impl` for `Nullable`", "test.ad:1:6\n"],
    );
}

#[test]
fn generic_methods() {
    // 書いた型引数を表示する
    check_main(
        "System::Collections::Generic::Dictionary::<string, i32>::Nope();",
        &["error[E0014]", "for type `Dictionary<string, i32>`"],
    );
    check_main(
        "Vec::<i32>::nope();",
        &["error[E0014]", "for type `Vec<i32>`"],
    );
    check_main(
        "System::Activator::CreateInstance();",
        &[
            "type annotations needed for the generic arguments of `CreateInstance`",
            "help:",
            "`CreateInstance::<i32>`",
        ],
    );
    check_main(
        "System::Threading::Tasks::Task::FromResult::<i32, i32>(1);",
        &["`FromResult` takes 1 generic argument but 2 generic arguments were supplied"],
    );
    check_main(
        "System::Threading::Tasks::Task::Run::<i32>(|| \"a\");",
        &[
            "no overload of `Run` takes `(|| -> string)`",
            "`(fn() -> i32 + Send)`",
        ],
    );
    check_main(
        "let f = System::Threading::Tasks::Task::FromResult;",
        &[
            "type annotations needed for this function",
            "help:",
            "`f::<i32>`",
        ],
    );
    check_main(
        "let v = Vec::<string>::new(); System::Linq::Enumerable::Sum(&v);",
        &["no overload of `Sum`", "`(IEnumerable<i32>)`"],
    );
    check_main(
        "let v = Vec::<i32>::new(); System::Linq::Enumerable::Count(v); v.len();",
        &["use of moved value: `v`"],
    );
    check_main(
        "let v = Vec::<i32>::new(); v.Sort();",
        &["error[E0030]", "`Sort`", "`v`"],
    );
    check_main(
        "let mut v = Vec::<i32>::new(); v.Sort(1, 2);",
        &["no overload of `Sort`", "`(Comparison<i32>)`"],
    );
    check_main(
        "System::Math::PI::<i32>;",
        &["`PI` takes no generic arguments"],
    );
}

#[test]
fn cast() {
    check_main(
        "System::Random() as System::Text::StringBuilder;",
        &["error[E0020]", "`StringBuilder`"],
    );
    check_main("\"a\" as System::Byte;", &["error[E0020]", "`u8`"]);
    check_main(
        "let v = [1]; &v as System::Collections::Generic::IEnumerable<i32>;",
        &["error[E0020]", "`IEnumerable<i32>`"],
    );
    check_main("\"a\" as System::IntPtr;", &["error[E0020]", "`IntPtr`"]);
    check_main(
        "System::DayOfWeek::Monday == System::DateTimeKind::Utc;",
        &["error[E0012]"],
    );
    check_main(
        "System::DayOfWeek::Monday + System::DayOfWeek::Monday;",
        &["error[E0024]"],
    );
}

#[test]
fn invalid_link() {
    // 指定が正しくないこと以外のエラーは、報告しない
    let extern_a = "extern { struct A {} impl A { fn f() {} } } fn main() { A::f(); }";
    let count = "due to 1 previous error";
    for name in [
        "//server/share/a.dll",
        r"\\\\server\\share\\a.dll",
        r"\\\\?\\UNC\\server\\share\\a.dll",
        r"\\??\\UNC\\server\\share\\a.dll",
    ] {
        check(
            &format!("#[link(name=\"{name}\")]\n{extern_a}"),
            &["is a file on the network", "test.ad:2:1\n", count],
        );
    }
    // ILに、別の内容を書き込めないようにする
    for name in [
        ".dll",
        "lib/.dll",
        "a'b.dll",
        "a' {} .assembly 'b.dll",
        r#"a\"b.dll"#,
        "a[b].dll",
        r"a\nb.dll",
    ] {
        check(
            &format!("#[link(name=\"{name}\")]\n{extern_a}"),
            &["invalid file name: ", "test.ad:2:1\n", count],
        );
    }
    // コンパイラが同じ名前のファイルを出力するので、指定したものは使えない
    for name in ["adelie_std.dll", "lib/Adelie_STD.dll"] {
        let source = format!("#[link(name=\"{name}\")]\n{extern_a}");
        check_files(
            &[("test.ad", &source[..]), (name, "")],
            &[
                &format!("the name of `{name}` is used by the compiler"),
                "test.ad:2:1\n",
                count,
            ],
        );
    }
    let token = "publickeytoken=\"B0 3F 5F 7F 11 D5 0A 3A\"";
    for link in ["name=\"\"", "name=\"a\"", token] {
        check(
            &format!("#[link({link})]\n{extern_a}"),
            &["specify the `.dll` file", "test.ad:2:1\n", count],
        );
    }
    for token in [
        "",
        "00",
        "B0 3F 5F 7F 11 D5 0A 3",
        "B0 3F 5F 7F 11 D5 0A 3A 00",
        "00 00 00 00 00 00 00 0) }",
    ] {
        check(
            &format!("#[link(name=\"a.dll\", publickeytoken=\"{token}\")]\n{extern_a}"),
            &[
                "invalid `publickeytoken`: ",
                "write 16 hexadecimal digits",
                "test.ad:2:1\n",
                count,
            ],
        );
    }
}

#[test]
fn link() {
    check(
        "#[link(name=\"lib/Nothing.dll\")] extern {} fn main() {}",
        &["file not found: `lib/Nothing.dll`", "help:", "`test.ad`"],
    );
}

#[test]
#[cfg(not(windows))]
fn windows_forms() {
    check(
        "use System::Windows::Forms::Form; fn main() {}",
        &["error[E0032]", "help: Windows Forms"],
    );
    check_main(
        "System::Windows::Forms::Form();",
        &[
            "could not find `Forms` in `System::Windows`",
            "help: Windows Forms",
        ],
    );
}

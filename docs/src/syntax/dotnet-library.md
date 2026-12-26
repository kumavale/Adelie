# .NET libraries

You can use the .NET libraries without declaring them. Write the namespaces in the same way as modules.

```rust
use System::DateTime;
use System::IO::Path;

fn main() {
    let date = DateTime::.ctor(2024, 2, 29);
    println!(date.ToString("yyyy-MM-dd"));  // 2024-02-29
    println!(Path::GetExtension("main.ad"));  // .ad

    // You can also write the whole path from the namespace, without `use`
    println!(System::Math::Max(3, 5));  // 5
}
```

## Corresponding syntax

| C#                              | Adelie                            |
| :------------------------------ | :-------------------------------- |
| `using System.IO;`              | `use System::IO::*;`              |
| `new Button()`                  | `Button::.ctor()`                 |
| `Math.Max(3, 5)`                | `Math::Max(3, 5)`                 |
| `Math.PI`                       | `Math::PI`                        |
| `text.Length`                   | `text.get_Length()`               |
| `button.Text = "OK";`           | `button.set_Text("OK");`          |
| `button.Click += (s, e) => { }` | `button.add_Click(\|s, e\| { });` |
| `DayOfWeek.Monday`              | `DayOfWeek::Monday`               |
| `(Button)sender`                | `sender as Button`                |

- The name of constructors is `.ctor`.
- Adelie has no properties, so use the methods with the prefix `get_` to read them, and `set_` to write them.
- Use the methods with the prefix `add_` to add event handlers, and `remove_` to remove them.

```rust
use System::DayOfWeek;
use System::DateTime;
use System::Text::StringBuilder;

fn main() {
    let text = StringBuilder::.ctor("PI = ");
    text.Append(System::Math::PI).set_Length(9);
    println!(text.ToString());  // PI = 3.14
    println!(text.get_Length());  // 9

    let date = DateTime::.ctor(2024, 2, 29);
    println!(date.get_DayOfWeek() == DayOfWeek::Thursday);  // True
}
```

For overloaded methods, the one that fits the types of the arguments is chosen.

## Corresponding types

The types of the arguments and return values correspond as follows.

| .NET type                          | Adelie                                              |
| :--------------------------------- | :-------------------------------------------------- |
| `int`, `long`, `float`, `double`   | `i32`, `i64`, `f32`, `f64`                          |
| `bool`, `char`, `string`           | `bool`, `char`, `string`                            |
| `T[]`, `List<T>`                   | `Vec<T>`                                            |
| `ref T`, `out T`                   | `&T`                                                |
| `Action<int>`, `Func<int, string>` | `fn(i32)`, `fn(i32) -> string`                      |
| Delegates such as `EventHandler`   | The type with the same name. Closures can be passed |

```rust
use System::Int32;

fn main() {
    let words = "a,b,c".Split(',');
    println!(words.len());  // 3
    println!(System::String::Join("-", words));  // a-b-c

    let mut number = 0;
    if Int32::TryParse("42", &number) {
        println!(number + 1);  // 43
    }
}
```

If there is a corresponding type, as for `System::Int32`, both names mean the same type.

`Action` is converted to a `fn` type only in the arguments and return values of methods. Methods that have `Action` in a type argument, such as `IEnumerable<Action>`, cannot be used. You cannot pass a `Vec` to a method that receives an `Action[]`, but you can pass the closures one after another as variadic arguments, as in `Parallel::Invoke(f, g)`.

## Generic types and methods

You can also use generic types such as `Dictionary<TKey, TValue>`, and generic methods. The type arguments can be omitted if [type inference](type-inference.md) determines them.

```rust
use System::Collections::Generic::Dictionary;
use System::Linq::Enumerable;

fn main() {
    let ages: Dictionary<string, i32> = Dictionary::.ctor();
    ages.Add("penguin", 3);
    ages.Add("cat", 5);
    println!(ages.get_Item("penguin"));  // 3
    println!(ages.ContainsKey("dog"));  // False

    let squares = Enumerable::Select(ages, |entry| entry.get_Value() * entry.get_Value());
    println!(System::String::Join(", ", squares));  // 9, 25
}
```

To write the type arguments, add `::<..>` after the name.

| C#                              | Adelie                                   |
| :------------------------------ | :--------------------------------------- |
| `new Dictionary<string, int>()` | `Dictionary::<string, i32>::.ctor()`     |
| `Enumerable.Empty<int>()`       | `Enumerable::Empty::<i32>()`             |
| `list.Select(x => x * x)`       | `Enumerable::Select(&list, \|x\| x * x)` |

`Vec<T>` is `List<T>`, so you can call the methods of `List<T>` directly. If you pass `&v` to a parameter that receives an `IEnumerable<T>` and so on, you can still use `v` afterwards.

```rust
use System::Linq::Enumerable;

fn main() {
    let mut v = Vec::new();
    v.push(3);
    v.push(1);
    v.push(2);
    v.Sort();
    println!(System::String::Join(",", &v));  // 1,2,3
    println!(Enumerable::Sum(&v));  // 6
    println!(v.len());  // 3
}
```

## for

You can take the elements out one by one with [`for`](control.md#for) if the type implements `System.Collections.Generic.IEnumerable<T>`.

```rust
use System::Collections::Generic::Dictionary;

fn main() {
    let ages = Dictionary::.ctor();
    ages.Add("Taro", 20);
    ages.Add("Hanako", 25);
    for entry in ages {
        println!("{}: {}", entry.get_Key(), entry.get_Value());
    }
}
```

```text
Taro: 20
Hanako: 25
```

`Dispose` is called when the loop ends, and also when it is exited with `break`, `return`, `?` and so on. In the following example, the file is closed when the loop is exited.

```rust
fn find(path: string, word: string) -> Option<string> {
    for line in System::IO::File::ReadLines(path) {
        if line.contains(word) { return Some(line); }
    }
    None
}
```

For types that only implement `IEnumerable` without a type argument, such as `ArrayList`, specify the type of the elements.

```rust
fn main() {
    let list = System::Collections::ArrayList::.ctor();
    list.Add("a");
    for text in System::Linq::Enumerable::Cast::<string>(list) {
        println!(text.len());  // 1
    }
}
```

## Closures

You can pass [closures](closure.md) to parameters that receive a delegate.

```rust
use System::Text::RegularExpressions::Regex;
use System::Threading::Tasks::Task;

fn main() {
    println!(Regex::Replace("a1b22", "[0-9]+", |m| "<" + m.get_Value() + ">"));  // a<1>b<22>

    let mut done = false;
    Task::Run(|| { done = true; }).Wait();
    println!(done);  // True
}
```

## Converting types

The value of a class can be converted to its base classes and `Object`. It is converted automatically when it is passed as an argument.  
Use `as` to convert it back from a base class to the original type. If the actual type is different, a .NET exception is thrown.

```rust
use System::Object;

fn main() {
    let object = 42 as Object;
    println!(object.ToString());  // 42
    println!(object as i32 + 1);  // 43
}
```

## What cannot be used

- Types that can only be placed on the stack, such as `Span<T>`
- Calling extension methods like `v.Select(..)`. Write `Enumerable::Select(&v, ..)`
- Omitting optional arguments. Write all arguments
- `try` and `catch` of exceptions. The program exits if an exception is thrown
- Inheriting classes, and implementing interfaces

## Versions of .NET

The information about the types is read from the version of the .NET SDK that the `dotnet` command uses. That version of .NET or a later one is required to run the program.  
Programs that use only the standard library of Adelie run on .NET 8.0 or later.

Programs that use Windows Forms run only on Windows.

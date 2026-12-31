# .NET libraries

What is often needed, such as files and regular expressions, is in the [standard library](../standard-library/standard-library.md). For the others, you can use the .NET libraries without declaring them. Write the namespaces in the same way as modules.

```rust
use System::DateTime;
use System::Numerics::BigInteger;

fn main() {
    let date = DateTime(2024, 2, 29);
    println!(date.ToString("yyyy-MM-dd")); // 2024-02-29
    println!(BigInteger::Pow(BigInteger(2), 70).ToString()); // 1180591620717411303424

    // You can also write the whole path from the namespace, without `use`
    println!(System::Convert::ToHexString([1, 171])); // 01AB
}
```

## Corresponding syntax

| C#                              | Adelie                               |
| :------------------------------ | :----------------------------------- |
| `using System.IO;`              | `use System::IO::*;`                 |
| `new Button()`                  | `Button()`                           |
| `new Button { Text = "OK" }`    | `Button { Text: "OK" }`              |
| `using var form = new Form();`  | `let form = Form();`                 |
| `Math.Max(3, 5)`                | `Math::Max(3, 5)`                    |
| `Math.PI`                       | `Math::PI`                           |
| `text.Length`                   | `text.get_Length()`                  |
| `button.Text = "OK";`           | `button.set_Text("OK");`             |
| `button.Click += (s, e) => { }` | `button.add_Click(\|s, e\| { });`    |
| `DayOfWeek.Monday`              | `DayOfWeek::Monday`                  |
| `sender as Button`              | `downcast::<Shared<Button>>(sender)` |

- Call the type to create its value. See [Creating objects](#creating-objects).
- Use the methods with the prefix `get_` to read properties, and `set_` to write them.
- Use the methods with the prefix `add_` to add event handlers, and `remove_` to remove them.
- `downcast` returns an `Option`. See [Converting types](#converting-types).

```rust
use System::DayOfWeek;
use System::DateTime;
use System::Text::StringBuilder;

fn main() {
    let text = StringBuilder("PI = ");
    text.Append(System::Math::PI).set_Length(9);
    println!(text.ToString()); // PI = 3.14
    println!(text.get_Length()); // 9

    let date = DateTime(2024, 2, 29);
    println!(date.get_DayOfWeek() == DayOfWeek::Thursday); // True
}
```

For overloaded methods, the one that fits the types of the arguments is chosen. If several methods fit equally well, an error is reported, so convert an argument with `as` to choose one of them.

The arguments can have [names](function.md#named-arguments), and the ones that have default values can be omitted. The names are the ones in the documentation of .NET, which start with a lowercase letter.

```rust
use System::Text::Json::Nodes::JsonNode;

fn main() {
    // JsonNode.Parse(string json, JsonNodeOptions? nodeOptions = default, JsonDocumentOptions documentOptions = default)
    let node = JsonNode::Parse("[1, 2]");
    println!(node.ToJsonString()); // [1,2]

    println!("7".PadLeft(totalWidth: 3, paddingChar: '0')); // 007
}
```

## Creating objects

To create an object, write the arguments of its constructor in `( )` after the name of the type. You can also write the values of its properties in `{ }` after them. If the constructor takes no arguments, `( )` can be omitted before `{ }`.

```rust
use System::IO::FileSystemWatcher;
use System::Text::StringBuilder;

fn main() {
    let text = StringBuilder { Capacity: 64 };
    println!(text.get_Capacity()); // 64

    let watcher = FileSystemWatcher(".") {
        IncludeSubdirectories: true,
        Filters: ["*.ad", "*.md"],
    };
    println!(watcher.get_Path()); // .
    println!(watcher.get_Filters().get_Count()); // 2
}
```

The names in `{ }` can be the following. They are set in the order in which they are written, after the constructor is called.

| Name                               | Value                                                                                             |
| :--------------------------------- | :------------------------------------------------------------------------------------------------ |
| Property or field                  | The value to set                                                                                  |
| Read-only property of a collection | The items to add to it, in `[ ]`                                                                  |
| Event                              | The closure to call. If you do not use the arguments of the event, they can be omitted: `\|\| ..` |

Properties declared with `init` in C# can be set only here. They have no method with the prefix `set_`.

Because the values can also be objects, you can write the structure of a window as it is. To use a control after that, store it in a variable first.

```rust,no_run
use System::Windows::Forms::{Application, Button, Form, Label};

fn main() {
    let label = Label { Text: "Hello" };
    let form = Form {
        Text: "Example",
        Controls: [
            label,
            Button { Text: "Change", Top: 40, Click: || label.set_Text("Changed") },
            Button { Text: "Close", Top: 80, Click: || Application::Exit() },
        ],
    };
    Application::Run(form);
}
```

The value of a .NET struct created without arguments, as in `Point()`, has `0`, `false` and so on in all of its fields. Structs with public fields, such as `System::Numerics::Vector2`, are created like the [structs](data-types.md#struct-types) of Adelie: write all of the fields in `{ }`.

## Corresponding types

The types of the arguments and return values correspond as follows.

| .NET type                            | Adelie                                                                                                 |
| :----------------------------------- | :----------------------------------------------------------------------------------------------------- |
| `sbyte`, `short`, `int`, `long`      | `i8`, `i16`, `i32`, `i64`                                                                              |
| `byte`, `ushort`, `uint`, `ulong`    | `u8`, `u16`, `u32`, `u64`                                                                              |
| `float`, `double`                    | `f32`, `f64`                                                                                           |
| `bool`, `char`, `string`             | `bool`, `char`, `string`                                                                               |
| `T[]`, `List<T>`                     | `Vec<T>`                                                                                               |
| `(int, string)` (`ValueTuple`)       | `(i32, string)`                                                                                        |
| `ref T`, `out T`                     | `&mut T`                                                                                               |
| `in T`                               | `&T`                                                                                                   |
| Classes that implement `IDisposable` | The class for a value that you [created](#creating-objects), and [`Shared<T>`](#shared) for the others |
| `Action<int>`, `Func<int, string>`   | `fn(i32)`, `fn(i32) -> string`                                                                         |
| Delegates such as `EventHandler`     | The type with the same name. Closures can be passed                                                    |

```rust
use System::Int32;

fn main() {
    let words = "a,b,c".Split(',');
    println!(words.len()); // 3
    println!(System::String::Join("-", words)); // a-b-c

    let mut number = 0;
    if Int32::TryParse("42", &mut number) {
        println!(number + 1); // 43
    }
}
```

If there is a corresponding type, as for `System::Int32`, both names mean the same type.

An [array](data-types.md#array-type) can also be passed to a parameter of type `T[]`. It is not copied, so the method can change its elements. A `T[]` that a method returns is always a `Vec<T>`, because its length is not known at compile time.

```rust
let a = [3, 1, 2];
System::Array::Sort(&a);
assert_eq!(a, [1, 2, 3]);
```

`Action` is converted to a `fn` type only in the arguments and return values of methods, and when it is taken out of an object, as in `downcast::<Action>(object)`. Methods that have `Action` in a type argument, such as `IEnumerable<Action>`, cannot be used. You cannot pass a `Vec` to a method that receives an `Action[]`, but you can pass the closures one after another as variadic arguments, as in `Parallel::Invoke(f, g)`.

## Generic types and methods

You can also use generic types such as `Dictionary<TKey, TValue>`, and generic methods. The type arguments can be omitted if [type inference](type-inference.md) determines them.

```rust
use System::Collections::Generic::Dictionary;
use System::Linq::Enumerable;

fn main() {
    let ages: Dictionary<string, i32> = Dictionary();
    ages.Add("penguin", 3);
    ages.Add("cat", 5);
    println!(ages.get_Item("penguin")); // 3
    println!(ages.ContainsKey("dog")); // False

    let squares = Enumerable::Select(ages, |entry| entry.get_Value() * entry.get_Value());
    println!(System::String::Join(", ", squares)); // 9, 25
}
```

To write the type arguments, add `::<..>` after the name.

| C#                              | Adelie                                   |
| :------------------------------ | :--------------------------------------- |
| `new Dictionary<string, int>()` | `Dictionary::<string, i32>()`            |
| `Enumerable.Empty<int>()`       | `Enumerable::Empty::<i32>()`             |
| `list.Select(x => x * x)`       | `Enumerable::Select(&list, \|x\| x * x)` |

The type arguments must implement [`Copy`](standard-trait.md#copy), because a .NET object can return the same value many times. For example, `Vec<i32>` cannot be used as the values of a `Dictionary`. Use the [collections](data-types.md#other-collections) of the standard library for such types.

```rust
use std::collections::HashMap;
use System::Collections::Generic::Dictionary;

struct Tags { items: Vec<string> }

fn main() {
    let tags = Dictionary::<string, Tags>(); // compile error

    let mut tags = HashMap::new();
    tags.insert("cat", Tags { items: Vec::from(["small", "cute"]) });
    println!(tags[&"cat"].items.len()); // 2
}
```

`Vec<T>` is `List<T>`, so you can also call the methods of `List<T>`. If you pass `&v` to a parameter that receives an `IEnumerable<T>` and so on, you can still use `v` afterwards.

```rust
use System::Linq::Enumerable;

fn main() {
    let mut v = Vec::from([3, 1, 2]);
    v.InsertRange(1, [5, 4]);
    println!(System::String::Join(",", &v)); // 3,5,4,1,2
    println!(Enumerable::Sum(&v)); // 15
    println!(v.len()); // 5
}
```

### LINQ

The methods of LINQ that return an `IEnumerable<T>`, such as `Where` and `Select`, do not read the elements until you iterate over the result. While the result is in use, you cannot change the `Vec` or the array that you passed with `&`. To change it, copy the elements into a new `Vec` with `ToList`.

```rust
use System::Linq::Enumerable;

fn main() {
    let mut numbers = Vec::from([1, 2, 3]);
    let large = Enumerable::Where(&numbers, |n| n > 1);
    numbers.push(4); // compile error
    println!(Enumerable::Count(large)); // 2

    let large = Enumerable::ToList(Enumerable::Where(&numbers, |n| n > 1));
    numbers.push(4);
    println!(large.len()); // 2
}
```

To return the result from a function, pass the `Vec` itself instead of a reference. The other types that refer to the original `Vec`, such as `ReadOnlyCollection<T>`, are treated in the same way.

## for

You can take the elements out one by one with [`for`](control.md#for) if the type implements `System.Collections.Generic.IEnumerable<T>`.

```rust
use System::Collections::Generic::Dictionary;

fn main() {
    let ages = Dictionary();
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
    let list = System::Collections::ArrayList();
    list.Add("a");
    for text in System::Linq::Enumerable::Cast::<string>(list) {
        println!(text.len()); // 1
    }
}
```

## Closures

You can pass [closures](closure.md) to parameters that receive a delegate.

```rust
use System::Threading::Tasks::Task;

fn main() {
    println!(System::Array::FindIndex([3, 8, 5], |n| n % 2 == 0)); // 1

    let task = Task::Run(|| (1..<=100).sum());
    println!(task.get_Result()); // 5050
}
```

The closures passed to the types in `System::Threading` and `System::Timers`, such as `Task`, `Parallel` and `Thread`, run on other threads. They [cannot change the variables outside them](closure.md#closures-on-other-threads).

If you store a closure in a .NET object, such as a `Dictionary`, the object is treated as if it were the closure. While a reference to a variable that the closure changes is in use, you cannot call the closures in the object.

```rust
use System::Collections::Generic::Dictionary;

fn main() {
    let mut numbers = Vec::from([1]);
    let actions = Dictionary();
    actions.Add("add", || numbers.push(2));
    let first = &numbers[0];
    actions.get_Item("add")(); // compile error
    println!(*first); // 1
    actions.get_Item("add")();
    println!(numbers.len()); // 2
}
```

> The compiler does not know when .NET calls the closures passed to events, such as `button.add_Click`, so it does not check them. If such a closure changes a `Vec` while a reference to its element is in use, the reference keeps referring to the old value or another element. This can happen when you change a control while using the reference, and the event of the control calls the closure.

> The compiler does not know which thread the other types use. For example, `FileSystemWatcher` calls the closures passed to its events on another thread. Do not change the same variable from several threads, because the result is not predictable. Use [`std::sync`](../std/sync.html) in such closures.

## Converting types

The value of a class can be converted to its base classes, its interfaces and `Object` with `as`. It is converted automatically when it is passed as an argument.

```rust
use System::Object;

fn main() {
    let object = 42 as Object;
    println!(object.ToString()); // 42
}
```

`as` cannot convert it back, because the variable may refer to a value of another type. Use [`std::any::downcast`](../std/any.html#downcast), which returns `None` if the actual type is different.

```rust
use std::any::downcast;
use System::Object;

fn main() {
    show(42); // the number 42
    show("a"); // something else
}
fn show(value: Object) {
    if let Some(number) = downcast::<i32>(value) {
        println!("the number {number}");
    } else {
        println!("something else");
    }
}
```

- If you are sure of the type, write `downcast::<i32>(value).unwrap()`
- The type must implement [`Copy`](standard-trait.md#copy), because the same object can be converted many times. For a class that implements `IDisposable`, write [`Shared<T>`](#shared)
- To convert an [owned](#disposing-of-objects) value, refer to it without moving it, as in `downcast::<Shared<MemoryStream>>(stream as Object)`
- The type cannot contain a [generic parameter](generics.md). Pass `downcast::<i32>` to the generic function as an argument of the type `fn(Object) -> Option<T>` instead

## Disposing of objects

Objects such as files and windows must be closed when they are not used anymore. Adelie closes them automatically. When a value of a class that implements `System.IDisposable` is [dropped](ownership.md#dropping-values), its `Dispose` is called. You do not need to write anything like `using` in C#.

```rust
use System::IO::{File, StreamWriter};

fn main() {
    save("hello.txt", "Hello!");
    println!(File::ReadAllText("hello.txt")); // Hello!
    File::Delete("hello.txt");
}
fn save(path: string, text: string) {
    let writer = StreamWriter(path);
    writer.Write(text);
    // The file is closed here
}
```

A value that you [created](#creating-objects) is **owned** by the program. It is [moved](ownership.md#moving-values) instead of copied, unlike the values of the other classes, so that `Dispose` is not called while the value is still in use. To pass it to a function without moving it, use a reference such as `&StreamWriter`.

### Passing values to .NET

When you pass an owned value to a .NET method, its ownership is passed to .NET. `Dispose` is not called automatically anymore, because the receiver usually does it. For example, a form disposes of its buttons. You can still use the value after that, but you cannot move it.

```rust
use System::IO::{MemoryStream, StreamWriter};

fn main() {
    let stream = MemoryStream();
    let writer = StreamWriter(stream);
    writer.Write("abc");
    writer.Flush();
    println!(stream.get_Length()); // 3
    drop(writer); // Also closes `stream`
    println!(stream.get_CanRead()); // False
    drop(stream); // compile error
}
```

If the method only uses the value while it is running, pass a reference to keep the ownership.

```rust
use System::IO::{File, MemoryStream};

fn main() {
    let source = File::OpenRead("main.ad");
    let copy = MemoryStream();
    source.CopyTo(&copy);
    println!(copy.get_CanRead()); // True
}
```

### Shared

The type of a value that is not owned by the program is `Shared<T>`. `Dispose` is not called for it automatically. The values that .NET methods return and pass to closures are `Shared<T>`, because they may also be used somewhere else. `Shared<T>` has the same methods as `T`, and is copied like the values of the other classes.

You can also create it from an owned value. Use it to refer to a value whose owner is somewhere else.

| Function          | Description                                                                         |
| :---------------- | :---------------------------------------------------------------------------------- |
| `Shared::new(&x)` | Refers to `x` without owning it                                                     |
| `Shared::leak(x)` | Moves `x`, and gives up the ownership. `Dispose` is not called for it automatically |

```rust
use System::Windows::Forms::{Form, Label};

fn main() {
    let mut counter = Counter::new();
    counter.increment();
    println!(counter.label.get_Text()); // 1
}
struct Counter {
    form: Form,
    label: Shared<Label>,
    count: i32,
}
impl Counter {
    fn new() -> Counter {
        let label = Label();
        let form = Form { Controls: [label] };
        Counter { form, label: Shared::new(&label), count: 0 }
    }
    fn increment(&mut self) {
        self.count += 1;
        self.label.set_Text(self.count.to_string());
    }
}
```

If you use a `Shared<T>` value after `Dispose` was called, many methods throw a .NET exception.

### Notes

- Timers, and windows opened with `form.Show()`, stop working when the variable goes out of scope. Store them in a variable that lives long enough, or use `Shared::leak`.
- A value used in a [closure](closure.md#capturing-variables) is dropped at the end of the scope where the variable is declared, even if the closure is still used after that.
- .NET collections such as `Dictionary` do not call `Dispose` for their values. `Vec` does.
- You cannot pass a `Vec` of owned values to the generic methods of .NET, such as `Enumerable::Select`. Use a `for` loop, or a `Vec` of `Shared<T>`.
- .NET does not call `Dispose` for some of the values it receives, such as the font passed to `set_Font`, and a button removed with `Controls.Remove`. They are released by the garbage collector at some point. To release them earlier, call `Dispose()` yourself.
- To pass a closure that creates such a value to .NET, give up the ownership, as in `|| Shared::leak(MemoryStream())`.

## Exceptions

If an exception is thrown, the program shows it and exits. It also shows the functions that were being called, and the lines in the source.

```rust,no_run
use System::Int32;

fn main() {
    println!(parse("two"));
}
fn parse(text: string) -> i32 {
    Int32::Parse(text)
}
```

```
Unhandled exception. System.FormatException: The input string 'two' was not in a correct format.
   ...
   at crate.parse(String text) in main.ad:line 7
   at crate.main() in main.ad:line 4
```

- The first function is the one that threw the exception. The functions of .NET and the standard library are shown without the lines
- For a statement written on several lines, the first line is shown
- .NET may omit small functions, because it copies their code into the functions that call them

To handle an exception, pass a closure to `std::exception::catch`. It returns the value of the closure in `Ok`, or the exception in `Err`, as a [`Result`](option-result.md#result).

```rust
use std::exception::catch;
use System::Exception;
use System::Int32;

fn main() {
    println!(sum("1", "2")); // Ok(3)
    match sum("1", "two") {
        Ok(sum) => println!(sum),
        Err(error) => println!("cannot calculate: {error}"),
    }
}
fn sum(a: string, b: string) -> Result<i32, Exception> {
    let a = catch(|| Int32::Parse(a))?;
    let b = catch(|| Int32::Parse(b))?;
    Ok(a + b)
}
```

- `println!` shows the message of the exception
- To handle only some types of exceptions, use [`downcast`](#converting-types), as in `if let Some(error) = downcast::<FormatException>(error)`
- The changes that the closure made before the exception are not undone
- An index that is out of range, a key that is not in a `HashMap`, and a division by `0` are also exceptions, whose messages contain the position in the source, as in `division by zero (main.ad:3:13)`. If they can happen, use the methods that return an `Option` instead, such as `get()` and `checked_div()`, so that you cannot forget to handle them
- [`panic!`](../std/builtin.html#panic) is not an exception, so the program exits even in `catch`

## What cannot be used

- Types that can only be placed on the stack, such as `Span<T>`
- Calling extension methods like `v.Select(..)`. Write `Enumerable::Select(&v, ..)`
- Inheriting classes, and implementing interfaces
- Changing `readonly` fields
- Pointers, multidimensional arrays, `volatile` fields, static abstract methods, and enums in generic types

## Versions of .NET

The information about the types is read from the version of the .NET SDK that the `dotnet` command uses. That version of .NET or a later one is required to run the program.  
Programs that use only the standard library of Adelie run on .NET 10.0 or later.

Programs that use Windows Forms run only on Windows.

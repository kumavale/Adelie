# External dlls

With `#[link]`, you can also use managed dlls that are not included in the .NET SDK. To use the libraries that are published on NuGet, write them as [packages](../getting-started/packages.md) instead. [Libraries](../getting-started/libraries.md) written in Adelie do not need `#[link]`, either.

The following C# library is used as an example.

```csharp
namespace MyLibrary;

public class Greeter
{
    public string Name;

    public Greeter(string name) { Name = name; }

    public string Greet(int count) => $"Hello, {Name}! x{count}";

    public static int Add(int a, int b) => a + b;
}
```

Set `name` to the path of the dll, relative to the directory of `adelie.toml`, or of the first file (the one with the `main` function) if there is no `adelie.toml`. Files on the network cannot be specified, such as `\\server\share`, and symbolic links to the network are not followed. The file must have the same name as the assembly in it, because .NET finds it by this name.

```rust,ignore
#[link(name = "lib/MyLibrary.dll")]
extern {}

use MyLibrary::Greeter;

fn main() {
    let mut greeter = Greeter("Adelie");
    println!(greeter.Greet(3)); // Hello, Adelie! x3

    greeter.Name = "Penguin";
    println!(greeter.Name); // Penguin

    println!(Greeter::Add(1, 2)); // 3
}
```

When you compile the program, the dll is copied to the same directory as the executable file. It is not embedded in the executable file, so it is also needed to run the program.  
It is used in the same way as the [.NET libraries](dotnet-library.md).

If several dlls contain a type with the same name, they are different types, and the program cannot use that name. Functions that receive and return such types can still be called.

## Declaring the types

You can also declare the `class`, `struct`, `enum` and `fn` defined in the dll in an `extern` block. This is usually not necessary.

```rust
#[link(name = "System.Console.dll", publickeytoken = "B0 3F 5F 7F 11 D5 0A 3A")]
extern {
    mod System {
        struct Console {}
        impl Console {
            fn WriteLine(_: string) {}
        }
    }
}

fn main() {
    System::Console::WriteLine("hello");
}
```

In the `link` attribute, set `name` to the name of the dll, and `publickeytoken` to the public key token with 16 hexadecimal digits.  
The namespaces of .NET are represented with the `mod` keyword.  
You do not have to declare everything that is defined in the dll. It is enough to declare the names of the structs, fields and so on that you use in Adelie.

A class can contain other classes. Write the name of the outer class to use them, as in `Control::ControlCollection`. It can be omitted inside the outer class.

```rust
#[link(name = "System.Windows.Forms.dll", publickeytoken = "B7 7A 5C 56 19 34 E0 89")]
extern {
    mod System {
        mod Windows {
            mod Forms {
                class Control {
                    class ControlCollection {}
                    impl ControlCollection {
                        fn Add(&self, _: Control) {}
                    }
                }
                impl Control {
                    fn get_Controls(&self) -> Control::ControlCollection {}
                }
            }
        }
    }
}
```

# std

The standard library is written in Adelie itself. The source is in [library/std](https://github.com/kumavale/Adelie/tree/main/library/std).  
Only the items that are used by the program are included in the output.

| Name                                           | `use`      | Description                                    |
| :--------------------------------------------- | :--------- | :--------------------------------------------- |
| [Built-in functions](builtin.md)               | Not needed | `println!` and so on                           |
| [Methods of primitive types](primitive.md)     | Not needed | `"a".len()` and so on                          |
| [`Box`](#box), [`Vec`](#vec)                   | Not needed | Types that contain values                      |
| [`Option`](#option), [`Result`](#result)       | Not needed | Types for missing values and failures          |
| [`Shared`](../syntax/dotnet-library.md#shared) | Not needed | References to .NET objects without owning them |
| [Standard traits](../syntax/standard-trait.md) | Not needed | `Copy`, `Eq`, `Display` and so on              |
| [`std::cmp`](#stdcmp)                          | Needed     | The result of a comparison                     |
| [`std::embed`](#stdembed)                      | Needed     | Files embedded in the program                  |
| [`std::env`](#stdenv)                          | Needed     | The environment of the program                 |
| [`std::exception`](#stdexception)              | Needed     | Handling the exceptions of .NET                |
| [`std::fs`](#stdfs)                            | Needed     | Files                                          |
| [`std::http`](#stdhttp)                        | Needed     | Communicating with HTTP                        |
| [`std::io`](#stdio)                            | Needed     | The errors of files and communication          |
| [`std::iter`](#stditer)                        | Needed     | The results of the methods of iterators        |
| [`std::json`](#stdjson)                        | Needed     | Converting values to JSON and back             |
| [`std::mem`](#stdmem)                          | Needed     | Replacing the values of variables              |
| [`std::net`](#stdnet)                          | Needed     | Communicating with TCP and UDP                 |
| [`std::ops`](#stdops)                          | Needed     | The operator traits, and ranges                |
| [`std::process`](#stdprocess)                  | Needed     | Exiting the program                            |
| [`std::thread`](#stdthread)                    | Needed     | Threads                                        |
| [`std::time`](#stdtime)                        | Needed     | Time                                           |
| [`std::webview`](#stdwebview)                  | Needed     | Windows written in HTML                        |

The items that need `use` can also be used by writing the whole path, as in `std::process::exit(0)`.  
The names that you define take precedence over the names of the standard library.

## Box

| Function          | Description                |
| :---------------- | :------------------------- |
| `Box::new(value)` | Puts the value on the heap |

```rust
let mut a = Box::new(42);
*a += 1;
println!(*a);  // 43
```

## Vec

| Function                 | Description                                                                                                                                                |
| :----------------------- | :--------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Vec::new()`             | Creates an empty `Vec`                                                                                                                                     |
| `v.push(value)`          | Adds a value to the end                                                                                                                                    |
| `v.pop()`                | Removes the last element, and returns it as an [`Option`](#option). Returns `None` if it is empty                                                          |
| `v.insert(index, value)` | Inserts a value at `index`, and shifts the elements after it                                                                                               |
| `v.remove(index)`        | Removes the element at `index`, and returns it                                                                                                             |
| `v.truncate(len)`        | Keeps the first `len` elements, and removes the rest                                                                                                       |
| `v.clear()`              | Removes all elements                                                                                                                                       |
| `v.len()`                | Returns the number of elements                                                                                                                             |
| `v[index]`               | Reads or writes an element                                                                                                                                 |
| `v.iter()`               | Creates an [iterator](../syntax/iterator.md#arrays-and-vec) that copies the elements one by one. It can only be used if the type of the elements is `Copy` |
| `v.into_iter()`          | Moves `v`, and creates an iterator that takes the elements out one by one                                                                                  |

```rust
let mut v = Vec::new();
v.push(1);
v.push(2);
v[0] = 10;
v[1] += 1;
println!(v[0] + v[1]);  // 13
```

`Vec` implements the [standard traits](../syntax/standard-trait.md#types-that-already-implement-them) `Clone`, `Default`, `Eq` and `Ord`.

```rust
let mut a = Vec::new();
a.push(1);
let mut b = a.clone();
println!(a == b);  // True
b.push(2);
println!(a < b);  // True
```

## Option

An enum that is either `Some(value)`, which shows that there is a value, or `None`, which shows that there is none. See [Option and Result](../syntax/option-result.md) for how to use it.

| Function                            | Description                                                                             |
| :---------------------------------- | :-------------------------------------------------------------------------------------- |
| `o.is_some()`, `o.is_none()`        | Whether there is a value, or none                                                       |
| `o.is_some_and(f)`                  | Whether there is a value, and `f` returns `true` for it                                 |
| `o.unwrap()`                        | Takes the value out. `panic!`s if it is `None`                                          |
| `o.expect(message)`                 | The same as `unwrap()`, but shows `message` if it is `None`                             |
| `o.unwrap_or(value)`                | Takes the value out. Returns `value` if it is `None`                                    |
| `o.unwrap_or_else(f)`               | Takes the value out. Returns the result of `f()` if it is `None`                        |
| `o.unwrap_or_default()`             | Takes the value out. Returns `T::default()` if it is `None`                             |
| `o.map(f)`                          | Converts the value with `f`                                                             |
| `o.map_or(value, f)`                | Converts the value with `f`, and returns it. Returns `value` if it is `None`            |
| `o.and_then(f)`                     | Passes the value to `f`, and returns the resulting `Option`                             |
| `o.filter(f)`                       | Becomes `None` if `f` returns `false`. A reference to the value is passed to `f`        |
| `o.or(other)`, `o.or_else(f)`       | Returns `other` or the result of `f()` if it is `None`                                  |
| `o.ok_or(error)`, `o.ok_or_else(f)` | Converts it to a `Result`. If it is `None`, the error is `error` or the result of `f()` |
| `o.take()`                          | Returns the current value, and leaves `None` in its place                               |
| `o.replace(value)`                  | Returns the current value, and leaves `Some(value)` in its place                        |

```rust
let mut o = Some(3);
println!(o.filter(|n| *n > 5));  // None
println!(o.or(Some(1)));  // Some(3)
println!(o.replace(4));  // Some(3)
println!(o.take());  // Some(4)
println!(o.is_none());  // True
```

## Result

An enum that is either `Ok(value)`, which shows success, or `Err(error)`, which shows failure.

| Function                  | Description                                                                         |
| :------------------------ | :---------------------------------------------------------------------------------- |
| `r.is_ok()`, `r.is_err()` | Whether it succeeded, or failed                                                     |
| `r.ok()`                  | Returns the value of `Ok` as an `Option`                                            |
| `r.err()`                 | Returns the error of `Err` as an `Option`                                           |
| `r.unwrap()`              | Takes the value out. If it is `Err`, shows the error and `panic!`s                  |
| `r.expect(message)`       | The same as `unwrap()`, but shows `message` and the error if it is `Err`            |
| `r.unwrap_err()`          | Takes the error out. If it is `Ok`, shows the value and `panic!`s                   |
| `r.unwrap_or(value)`      | Takes the value out. Returns `value` if it is `Err`                                 |
| `r.unwrap_or_else(f)`     | Takes the value out. If it is `Err`, returns the result of passing the error to `f` |
| `r.unwrap_or_default()`   | Takes the value out. Returns `T::default()` if it is `Err`                          |
| `r.map(f)`                | Converts the value with `f`                                                         |
| `r.map_or(value, f)`      | Converts the value with `f`, and returns it. Returns `value` if it is `Err`         |
| `r.map_err(f)`            | Converts the error with `f`                                                         |
| `r.and_then(f)`           | Passes the value to `f`, and returns the resulting `Result`                         |
| `r.or_else(f)`            | Passes the error to `f`, and returns the resulting `Result`                         |

```rust
let ok: Result<i32, string> = Ok(3);
let err: Result<i32, string> = Err("failed");
println!(ok.map(|n| n + 1));  // Ok(4)
println!(err.map_err(|e| e.len()));  // Err(6)
println!(err.ok());  // None
println!(err.unwrap_or_else(|e| e.len()));  // 6
```

To use `unwrap()` and `expect()`, the type of the error must implement [`Display`](../syntax/standard-trait.md#display).

## std::cmp

`Ordering` is an enum that represents the result of a comparison with [`cmp`](../syntax/standard-trait.md#eq-and-ord): `Less`, `Equal` or `Greater`.

| Function        | Description                                         |
| :-------------- | :-------------------------------------------------- |
| `o.reverse()`   | Reverses the order                                  |
| `o.then(other)` | Returns `other` if it is `Equal`, and `o` otherwise |

```rust
use std::cmp::Ordering;

fn main() {
    let order = 1.cmp(&2);
    println!(order == Ordering::Less);  // True
    println!(order.reverse() == Ordering::Greater);  // True
    println!(Ordering::Equal.then(order) == Ordering::Less);  // True
}
```

## std::embed

`Dir` is a directory embedded in the program with [`include_dir!`](builtin.md#include_str).

| Function             | Description                                                                               |
| :------------------- | :---------------------------------------------------------------------------------------- |
| `dir.get(path)`      | Returns the content of the file as an `Option<Vec<u8>>`. It is `None` if there is no file |
| `dir.contains(path)` | Returns whether there is a file                                                           |
| `dir.paths()`        | Returns the paths of all files as a `Vec<string>`, in order                               |

The paths are relative to the embedded directory and separated by `/`, such as `images/logo.png`. Upper and lower case letters are distinguished.

```rust
use std::embed::Dir;

fn main() {
    show(&include_dir!("assets"));
}
fn show(files: &Dir) {
    for path in files.paths() {
        println!("{path}: {} bytes", files.get(path).unwrap().len());
    }
}
```

## std::env

| Function | Description                                                                                                |
| :------- | :--------------------------------------------------------------------------------------------------------- |
| `args()` | Returns the command line arguments as a `Vec<string>`. The first element is the path of the program itself |

```rust
use std::env;

fn main() {
    let args = env::args();
    for i in 1..args.len() {
        println!(args[i]);
    }
}
```

```
$ adelie run -q main.ad foo bar
foo
bar
```

## std::exception

| Function         | Description                                                                                                                                      |
| :--------------- | :----------------------------------------------------------------------------------------------------------------------------------------------- |
| `catch(closure)` | Calls `closure`, and returns its value in `Ok`. If an [exception](../syntax/dotnet-library.md#exceptions) of .NET is thrown, returns it in `Err` |

## std::fs

Reads and writes files. The text is in UTF-8. The results are a [`Result`](#result) whose error is [`std::io::Error`](#stdio), except for `exists`.

| Function               | Description                                                                      |
| :--------------------- | :------------------------------------------------------------------------------- |
| `read_to_string(path)` | Returns the whole text of the file                                               |
| `write(path, text)`    | Writes `text` to the file. The original text is removed                          |
| `copy(from, to)`       | Copies the file. If `to` already exists, it is overwritten                       |
| `rename(from, to)`     | Renames or moves the file or the directory. If `to` is a file, it is overwritten |
| `remove_file(path)`    | Removes the file                                                                 |
| `create_dir_all(path)` | Creates the directory, together with the directories that contain it             |
| `exists(path)`         | Returns whether there is a file or a directory, as a `bool`                      |

`File` is an open file. It is closed when it is [dropped](../syntax/ownership.md#dropping-values), so you do not need to close it yourself.

| Function             | Description                                                                                                                         |
| :------------------- | :---------------------------------------------------------------------------------------------------------------------------------- |
| `File::open(path)`   | Opens the file for reading                                                                                                          |
| `File::create(path)` | Opens the file for writing. The original text is removed                                                                            |
| `File::append(path)` | Opens the file for adding text to the end                                                                                           |
| `f.read_line()`      | Reads the next line as an `Option<string>`, without the line break (`\n` or `\r\n`). It is `None` at the end of the file            |
| `f.read_to_string()` | Reads the rest of the text                                                                                                          |
| `f.lines()`          | Moves `f`, and creates an [iterator](../syntax/iterator.md) that reads the lines one by one. The values are `Result<string, Error>` |
| `f.write(text)`      | Writes `text`. It does not add a line break                                                                                         |
| `f.flush()`          | Writes the text that is still in memory to the file. This is also done when the file is closed                                      |

```rust
use std::fs::{self, File};
use std::io::Error;

fn main() {
    match count_fruits("fruits.txt") {
        Ok(count) => println!(count),  // 2
        Err(error) => println!("cannot count: {error}"),
    }
}
fn count_fruits(path: string) -> Result<i32, Error> {
    save(path)?;
    let mut count = 0;
    for line in File::open(path)?.lines() {
        if line? != "" { count += 1; }
    }
    fs::remove_file(path)?;
    Ok(count)
}
fn save(path: string) -> Result<(), Error> {
    let mut file = File::create(path)?;
    file.write("apple\n\n")?;
    file.write("banana\n")
}
```

If the text cannot be written when the file is closed, a .NET exception is thrown. Call `flush()` at the end to receive the error as a `Result`. If `write` or `flush` fails, the file is closed.

## std::http

Sends requests to servers with HTTP or HTTPS, and receives the responses. With [`std::json`](#stdjson), you can send and receive the values of your types.

```rust
use std::http::{self, Error, Request};

#[derive(ToJson, FromJson)]
struct Todo { title: string, is_done: bool }

fn main() {
    match update() {
        Ok(count) => println!("{count} left"),
        Err(error) => println!("cannot update the list: {error}"),
    }
}
fn update() -> Result<i32, Error> {
    let todo = Todo { title: "Read the docs", is_done: false };
    Request::post("https://example.com/todos").json(&todo).send()?;

    let todos: Vec<Todo> = http::get("https://example.com/todos")?.json()?;
    let mut count = 0;
    for todo in &todos {
        if !todo.is_done { count += 1; }
    }
    Ok(count)
}
```

`http::get(url)` is the same as `Request::get(url).send()`. It waits until the whole response is received. In a program with a window, call it on another thread, as in the example of [`Handle`](#handle), because the window does not respond while it is waiting.

### Request

| Function                      | Description                                                                            |
| :---------------------------- | :------------------------------------------------------------------------------------- |
| `Request::get(url)`           | Creates a request that receives data. `url` begins with `https://` or `http://`        |
| `Request::post(url)`          | Creates a request that sends data. There are also `put`, `patch` and `delete`          |
| `Request::new(method, url)`   | Creates a request with another method, such as `"HEAD"`                                |
| `request.query(name, value)`  | Adds `name=value` to the end of the URL. Characters such as `&` are converted          |
| `request.header(name, value)` | Sets a header. The original one with the same name is replaced                         |
| `request.json(&value)`        | Sends the value as JSON. Its type must implement [`ToJson`](#stdjson)                  |
| `request.text(text)`          | Sends the text in UTF-8                                                                |
| `request.bytes(bytes)`        | Sends a `Vec<u8>`                                                                      |
| `request.timeout(duration)`   | Sets the time limit until the whole response is received. It is 30 seconds by default  |
| `request.max_size(bytes)`     | Sets the maximum size of the body to receive. It is 10485760 bytes (10 MiB) by default |
| `request.send()`              | Sends the request, and returns a `Result<Response, Error>`                             |

The functions other than `send` move the request and return it, so you can call them one after another. If a value is not correct, `send` returns an `Err`.

```rust
use std::http::{Error, Request};
use std::time::Duration;

fn search(word: string, token: string) -> Result<string, Error> {
    let response = Request::get("https://example.com/search")
        .query("q", word)  // https://example.com/search?q=..
        .header("Authorization", "Bearer " + token)
        .timeout(Duration::from_secs(5))
        .send()?;
    Ok(response.text())
}
```

- Use `query` instead of joining the text to the URL. Otherwise, characters such as `&` in the text can change the meaning of the URL.
- Do not write secrets such as API keys in the source, because they can be read from the executable file.

### Response

| Function                 | Description                                                                                            |
| :----------------------- | :----------------------------------------------------------------------------------------------------- |
| `response.json()`        | Converts the body from JSON to a type that implements [`FromJson`](#stdjson), and returns a `Result`   |
| `response.text()`        | Returns the body as a `string`. The encoding is the one in `Content-Type`, or UTF-8 if there is none   |
| `response.bytes()`       | Moves the response, and returns the body as a `Vec<u8>`                                                |
| `response.status()`      | Returns the status, such as `200`                                                                      |
| `response.header(name)`  | Returns the value of the header as an `Option<string>`. If there are several, it returns the first one |
| `response.headers(name)` | Returns all the values of the header as a `Vec<string>`                                                |
| `response.url()`         | Returns the URL of the response. If the request was redirected, it is different from the original one  |

### Error

`std::http::Error` is the error of the communication. `println!` shows its message.

| Function            | Description                                                                               |
| :------------------ | :---------------------------------------------------------------------------------------- |
| `e.kind()`          | Returns the kind of the error, as an `ErrorKind`                                          |
| `e.to_string()`     | Returns the message                                                                       |
| `e.into_response()` | Moves the error, and returns the response of `ErrorKind::Status` as an `Option<Response>` |

| `ErrorKind`    | Description                                                                                      |
| :------------- | :----------------------------------------------------------------------------------------------- |
| `Status(i32)`  | The server responded with a status other than 200 to 299, such as `404`                          |
| `Connection`   | The program could not connect to the server, or the connection was closed before the end         |
| `Tls`          | A secure connection could not be established, for example because the certificate is not correct |
| `TimedOut`     | The time limit was exceeded                                                                      |
| `TooLarge`     | The body is larger than the maximum size                                                         |
| `Redirect`     | The request was redirected too many times, or to a URL that is not safe                          |
| `InvalidInput` | The URL, a header or another value of the request is not correct                                 |
| `InvalidData`  | `json()` could not convert the body                                                              |
| `Other`        | The other errors, such as when the response is not in the form of HTTP                           |

```rust
use std::http::{self, ErrorKind};

fn main() {
    match http::get("https://example.com/todos/1") {
        Ok(response) => println!(response.text()),
        Err(error) if error.kind() == ErrorKind::Status(404) => println!("there is no such item"),
        Err(error) => println!(error),
    }
}
```

### Behavior

- The certificate of the server is always checked with HTTPS, and this cannot be disabled.
- Redirects are followed up to 10 times, but not from HTTPS to HTTP. When the server, the port or the scheme changes, only the headers `Accept`, `Accept-Language`, `Content-Type` and `User-Agent` are sent, because the others may contain secrets.
- Cookies are not saved. To send them, use `header`.
- Compressed responses are decompressed.
- `User-Agent` is `adelie` by default. To change it, use `header`.
- The proxy server that is set in Windows, or in environment variables such as `HTTPS_PROXY`, is used.

To do something else, such as receiving large files little by little, use `System::Net::Http::HttpClient` of [.NET](../syntax/dotnet-library.md).

## std::io

`Error` is the error of [`std::fs`](#stdfs) and [`std::net`](#stdnet). `println!` shows its message.

| Function                    | Description                                      |
| :-------------------------- | :----------------------------------------------- |
| `e.kind()`                  | Returns the kind of the error, as an `ErrorKind` |
| `e.to_string()`             | Returns the message                              |
| `Error::new(kind, message)` | Creates an error                                 |

| `ErrorKind`         | Description                                                              |
| :------------------ | :----------------------------------------------------------------------- |
| `NotFound`          | The file, the directory or the name of the other computer does not exist |
| `PermissionDenied`  | You are not allowed to do it                                             |
| `InvalidInput`      | The path, the address or another argument is not correct                 |
| `InvalidData`       | The text is not in UTF-8                                                 |
| `ConnectionRefused` | The other side does not accept connections                               |
| `ConnectionReset`   | The connection was closed by the other side                              |
| `TimedOut`          | The time limit was exceeded                                              |
| `AddrInUse`         | Another program is using the same address and port number                |
| `UnexpectedEof`     | The other side finished sending before all of the data was received      |
| `TooLarge`          | The data is larger than the maximum size                                 |
| `Other`             | The other errors, such as when another program is using the file         |

```rust
use std::fs;
use std::io::ErrorKind;

fn main() {
    let settings = match fs::read_to_string("settings.txt") {
        Ok(text) => text,
        // Use the default settings if there is no file
        Err(error) if error.kind() == ErrorKind::NotFound => "default",
        Err(error) => panic!("cannot read the settings: {error}"),
    };
    println!(settings);  // default
}
```

## std::iter

[`Iterator`](../syntax/iterator.md) can be used without `use`. The others are used when you write their types.

| Name                                                                                       | Description                                                    |
| :----------------------------------------------------------------------------------------- | :------------------------------------------------------------- |
| `Iterator`                                                                                 | The types whose values can be taken out one by one             |
| `Map`, `Filter`, `Take`, `TakeWhile`, `Skip`, `StepBy`, `Chain`, `Rev`, `Enumerate`, `Zip` | The results of the methods with the same names                 |
| `Step`                                                                                     | The types that can be used in ranges: integer types and `char` |

```rust
use std::iter::Step;
use std::ops::Range;

fn last<T: Step>(range: Range<T>) -> Option<T> { range.rev().next() }
fn main() {
    println!(last(0..5));  // Some(4)
    println!(last('a'..'c'));  // Some(b)
}
```

## std::json

Converts values to JSON, and JSON to values. To convert a struct or an enum that you define, write `#[derive(ToJson, FromJson)]` before its declaration.

```rust
use std::json;

#[derive(ToJson, FromJson)]
struct Config { name: string, sizes: Vec<i32>, theme: Theme, path: Option<string> }

#[derive(ToJson, FromJson)]
enum Theme { Light, Dark, Custom { color: string } }

fn main() {
    let mut config = Config { name: "a", sizes: Vec::new(), theme: Theme::Dark, path: None };
    config.sizes.push(1);
    println!(json::to_string(&config));  // {"name":"a","sizes":[1],"theme":"Dark","path":null}

    show("{\"name\":\"b\",\"sizes\":[2,3],\"theme\":\"Light\"}");  // b
    show("{\"name\":\"b\",\"sizes\":[2,\"3\"]}");  // `sizes[1]`: expected an integer, found a string
}
fn show(text: string) {
    match json::parse::<Config>(text) {
        Ok(config) => println!(config.name),
        Err(error) => println!(error),
    }
}
```

| Function                   | Description                                                               |
| :------------------------- | :------------------------------------------------------------------------ |
| `to_string(&value)`        | Converts a value to JSON                                                  |
| `to_string_pretty(&value)` | Converts a value to JSON with line breaks and indentation                 |
| `parse(text)`              | Converts JSON to a value. The error of the `Result` is `std::json::Error` |

### The form of JSON

| Type                                | JSON                                                                |
| :---------------------------------- | :------------------------------------------------------------------ |
| Integers and floating-point numbers | A number. `NaN` and infinities become `null`                        |
| `bool`                              | `true` or `false`                                                   |
| `string`, `char`                    | A string                                                            |
| `Vec<T>`, `[T; N]`, tuples          | An array. An array of Adelie (`[T; N]`) cannot be created from JSON |
| `Option<T>`                         | The value, or `null` for `None`                                     |
| `()`                                | `null`                                                              |
| `Box<T>`                            | The same as `T`                                                     |
| `struct S { x: i32 }`               | `{"x":1}`                                                           |
| `enum E { A }`                      | `"A"`                                                               |
| `enum E { A(i32) }`                 | `{"A":1}`                                                           |
| `enum E { A(i32, i32) }`            | `{"A":[1,2]}`                                                       |
| `enum E { A { x: i32 } }`           | `{"A":{"x":1}}`                                                     |

`parse` returns an `Err` if the JSON does not fit the type.

- All fields are required, except for those whose type is `Option`, which become `None`. Unknown fields are ignored
- Numbers outside the range of the type, and numbers such as `1.0` for an integer type, are errors
- It is an error if an object has the same name twice, or if arrays and objects are nested more than 64 levels deep

JavaScript cannot represent integers larger than 9007199254740991 exactly. If a program written in JavaScript reads the JSON, convert large `i64` and `u64` values to strings.  
Characters such as `<` are not escaped, so do not insert the JSON directly into HTML.

### Handling any JSON

`Value` is an enum that represents any JSON: `Null`, `Bool`, `Number`, `String`, `Array` and `Object`. Use it if the form of the JSON is not fixed.

```rust
use std::json::{self, Object, ToJson, Value};

fn main() {
    println!(sum(json::parse("[1,[2,{\"a\":3}],\"4\"]").unwrap()));  // 6

    let mut object = Object::new();
    object.insert("id", 1.to_json());
    object.insert("name", "a".to_json());
    println!(json::to_string(&object));  // {"id":1,"name":"a"}
}
fn sum(value: Value) -> f64 {
    match value {
        Value::Number(number) => number.as_f64().unwrap_or(0.0),
        Value::Array(items) => {
            let mut total = 0.0;
            for item in items { total += sum(item); }
            total
        }
        Value::Object(mut object) => {
            let mut total = 0.0;
            for name in object.keys() { total += sum(object.remove(name).unwrap()); }
            total
        }
        _ => 0.0,
    }
}
```

| Function                                    | Description                                                                                           |
| :------------------------------------------ | :---------------------------------------------------------------------------------------------------- |
| `value.into_array()`, `value.into_object()` | Moves the value, and returns the `Vec<Value>` or the `Object`. It is an `Err` if it is something else |
| `number.as_i64()`, `as_u64()`, `as_f64()`   | Returns the number as an `Option`. It is `None` if the type cannot represent it                       |
| `Object::new()`                             | Creates an empty object                                                                               |
| `object.insert(name, value)`                | Adds a value. If there is already one with the same name, it is replaced and returned as an `Option`  |
| `object.remove(name)`                       | Removes a value, and returns it as an `Option`                                                        |
| `object.take(name)`                         | Removes a value, and converts it to the required type. The result is a `Result`                       |
| `object.contains_key(name)`                 | Returns whether there is a value with the name                                                        |
| `object.keys()`                             | Returns the names as a `Vec<string>`                                                                  |
| `object.len()`, `object.is_empty()`         | Returns the number of the values, and whether there are none                                          |

### Deciding the form yourself

Implement `ToJson` and `FromJson` for a type to decide its JSON, for example if a name in the JSON cannot be the name of a field.

```rust
use std::json::{self, Error, FromJson, ToJson, Value};

struct Size { width: i32, height: i32 }

impl ToJson for Size {
    fn to_json(&self) -> Value { (self.width, self.height).to_json() }
}
impl FromJson for Size {
    fn from_json(value: Value) -> Result<Size, Error> {
        let (width, height) = FromJson::from_json(value)?;
        if width < 0 || height < 0 { return Err(Error::new("the size must not be negative")); }
        Ok(Size { width, height })
    }
}

fn main() {
    println!(json::to_string(&Size { width: 1, height: 2 }));  // [1,2]
    match json::parse::<Vec<Size>>("[[1,2],[3,-4]]") {
        Ok(sizes) => println!(sizes.len()),
        Err(error) => println!(error),  // `[1]`: the size must not be negative
    }
}
```

`Error::unexpected("a date", &value)` creates an error such as `expected a date, found a number`.

## std::mem

These functions are used to take a value out of a place that must always contain a value, such as a field that `&mut self` refers to.

| Function                | Description                                                                             |
| :---------------------- | :-------------------------------------------------------------------------------------- |
| `replace(place, value)` | Puts `value` in `place`, and returns the original value                                 |
| `take(place)`           | Puts `T::default()` in `place`, and returns the original value                          |
| `swap(a, b)`            | Swaps the values of `a` and `b`                                                         |
| `drop(value)`           | [Drops](../syntax/ownership.md#dropping-values) the value. It can be used without `use` |

```rust
use std::mem;

struct Editor { text: Vec<string> }
impl Editor {
    fn save(&mut self) -> Vec<string> { mem::take(&mut self.text) }
}
fn main() {
    let mut editor = Editor { text: Vec::new() };
    editor.text.push("Hello");
    println!(editor.save().len());  // 1
    println!(editor.text.len());  // 0

    let mut a = 1;
    let mut b = 2;
    mem::swap(&mut a, &mut b);
    println!("{} {}", a, b);  // 2 1
    println!(mem::replace(&mut a, 3));  // 2
    println!(a);  // 3
}
```

## std::net

Communicates with TCP and UDP. The results are a [`Result`](#result) whose error is [`std::io::Error`](#stdio).  
The data is not encrypted. To communicate with web servers, use [`std::http`](#stdhttp).

### TcpListener

Accepts the connections from other programs. The following program returns the lines that it receives.

```rust
use std::io::Error;
use std::net::{TcpListener, TcpStream};
use std::thread;

fn main() {
    let listener = TcpListener::bind("127.0.0.1:7878").unwrap();
    loop {
        let stream = listener.accept().unwrap();
        // Handle the connections at the same time
        thread::spawn_with(stream, |stream| {
            if let Err(error) = echo(stream) { println!("disconnected: {error}"); }
        });
    }
}
fn echo(mut stream: TcpStream) -> Result<(), Error> {
    while let Some(line) = stream.read_line()? {
        stream.write(line + "\n")?;
    }
    Ok(())
}
```

| Function                     | Description                                             |
| :--------------------------- | :------------------------------------------------------ |
| `TcpListener::bind(address)` | Starts accepting connections at `address`               |
| `listener.accept()`          | Waits for a connection, and returns it as a `TcpStream` |
| `listener.local_addr()`      | Returns the address as a `string`                       |

An address consists of a host and a port number, such as `127.0.0.1:7878`, `localhost:7878` and `[::1]:7878`. If the port number is `0`, an unused one is chosen.

With `127.0.0.1`, only the programs on the same computer can connect. To accept connections from other computers, use `0.0.0.0`. In that case, anyone who can reach the computer can connect, so do not trust the data that you receive.

### TcpStream

A connection. It is closed when it is [dropped](../syntax/ownership.md#dropping-values).

```rust
use std::io::Error;
use std::net::TcpStream;
use std::time::Duration;

fn ask(question: string) -> Result<string, Error> {
    let mut stream = TcpStream::connect("127.0.0.1:7878")?;
    stream.set_timeout(Some(Duration::from_secs(5)));
    stream.write(question + "\n")?;
    Ok(stream.read_line()?.unwrap_or(""))
}
```

| Function                                        | Description                                                                                                                          |
| :---------------------------------------------- | :----------------------------------------------------------------------------------------------------------------------------------- |
| `TcpStream::connect(address)`                   | Connects to `address`, such as `example.com:80`                                                                                      |
| `TcpStream::connect_timeout(address, duration)` | Same as `connect`, but with a time limit                                                                                             |
| `stream.read_line()`                            | Reads the next line as an `Option<string>`, without the line break (`\n` or `\r\n`). It is `None` if the other side finished sending |
| `stream.read_to_string()`                       | Reads the rest of the text until the other side finishes sending                                                                     |
| `stream.read_bytes(max)`                        | Waits for data, and returns up to `max` bytes as a `Vec<u8>`. It is empty if the other side finished sending                         |
| `stream.read_exact(len)`                        | Reads exactly `len` bytes as a `Vec<u8>`                                                                                             |
| `stream.write(text)`                            | Sends `text` in UTF-8. It does not add a line break                                                                                  |
| `stream.write_bytes(&bytes)`                    | Sends a `Vec<u8>`                                                                                                                    |
| `stream.shutdown_write()`                       | Tells the other side that you finished sending. You can still read                                                                   |
| `stream.set_timeout(duration)`                  | Sets the time limit of each call that reads or writes, as an `Option<Duration>`. There is no limit by default                        |
| `stream.set_max_size(bytes)`                    | Sets the maximum size that `read_line`, `read_to_string` and `read_exact` read at once. It is 10485760 bytes (10 MiB) by default     |
| `stream.set_nodelay(true)`                      | Sends small data immediately, without putting it together with the following data                                                    |
| `stream.local_addr()`, `stream.peer_addr()`     | Returns the address of this side or the other side as a `string`                                                                     |
| `stream.clone()`                                | Returns another value that uses the same connection. The connection is closed when all of them are dropped                           |

- The data may be received in different units from the ones in which it was sent, so `read_bytes` does not always return everything that the other side sent at once. Use lines, or send the length first and read with `read_exact`.
- If `write` fails, the connection is closed, because it is not known how much was sent. If a read exceeds the time limit, you can read again.
- To read and write at the same time, move the value returned by `clone()` to another thread with [`spawn_with`](#stdthread). Read with only one of the values.
- Read everything that the other side sends before you close the connection. Otherwise, the data that you sent last may not reach the other side.

### UdpSocket

Sends and receives data in units of up to about 65000 bytes, without connecting. The data may be lost, or arrive in a different order.

```rust
use std::net::UdpSocket;

fn main() {
    let a = UdpSocket::bind("127.0.0.1:0").unwrap();
    let b = UdpSocket::bind("127.0.0.1:0").unwrap();
    a.send_to(&"hello".to_bytes(), b.local_addr()).unwrap();

    let (bytes, from) = b.recv_from().unwrap();
    println!(string::from_utf8(&bytes).unwrap());  // hello
    println!(from == a.local_addr());  // True
}
```

| Function                          | Description                                                                                |
| :-------------------------------- | :----------------------------------------------------------------------------------------- |
| `UdpSocket::bind(address)`        | Uses `address` to send and receive data                                                    |
| `socket.send_to(&bytes, address)` | Sends a `Vec<u8>` to `address`                                                             |
| `socket.recv_from()`              | Waits for data, and returns it as a `Vec<u8>`, together with the address of the sender     |
| `socket.set_timeout(duration)`    | Sets the time limit of `recv_from`, as an `Option<Duration>`. There is no limit by default |
| `socket.local_addr()`             | Returns the address as a `string`                                                          |
| `socket.clone()`                  | Returns another value that uses the same address                                           |

Anyone can send data to the address, so check `from` and the data.

## std::ops

These traits represent the types that can calculate with [operators](../syntax/standard-trait.md#operators) such as `+`. You do not need `use` if you only use the operators.

| Trait                             | Types that implement it |
| :-------------------------------- | :---------------------- |
| `Add`                             | Numbers, `string`       |
| `Sub`, `Mul`, `Div`, `Rem`, `Neg` | Numbers                 |

```rust
use std::ops::{Add, Mul};

fn square_sum<T: Add + Mul + Copy>(a: T, b: T) -> T { a * a + b * b }
fn main() {
    println!(square_sum(3, 4));  // 25
    println!(square_sum(0.5, 1.0));  // 1.25
}
```

The types of [ranges](../syntax/iterator.md#ranges) are also in `std::ops`.

| Type                | How to create it                     | Fields         |
| :------------------ | :----------------------------------- | :------------- |
| `Range<T>`          | `a..b`                               | `start`, `end` |
| `RangeInclusive<T>` | `a..=b`, `RangeInclusive::new(a, b)` | None           |

## std::process

| Function     | Description                                                       |
| :----------- | :---------------------------------------------------------------- |
| `exit(code)` | Exits the program. `code` is the exit code, and `0` means success |

```rust
use std::process::exit;

fn main() {
    println!("done");
    exit(0);
}
```

## std::thread

| Function               | Description                                                                                                                 |
| :--------------------- | :-------------------------------------------------------------------------------------------------------------------------- |
| `spawn(f)`             | Starts another thread that runs `f`, and returns a `JoinHandle`                                                             |
| `spawn_with(value, f)` | Same as `spawn`, but moves `value` to the thread, and passes it to `f`                                                      |
| `handle.join()`        | Waits until the thread ends, and returns the return value of `f` as a `Result`. If a .NET exception was thrown, it is `Err` |
| `sleep(duration)`      | Stops the current thread for at least `duration`                                                                            |

```rust
use std::thread;

fn main() {
    let handle = thread::spawn(|| {
        let mut sum = 0;
        for i in 1..=100 { sum += i; }
        sum
    });
    println!("waiting");  // waiting
    println!(handle.join().unwrap());  // 5050
}
```

The values that call `drop`, such as files, [cannot be used in a closure](../syntax/closure.md#capturing-variables). Pass them with `spawn_with`.

```rust
use std::fs::File;
use std::thread;

fn main() {
    let file = File::create("log.txt").unwrap();
    let handle = thread::spawn_with(file, |mut file| file.write("done\n"));
    handle.join().unwrap().unwrap();
}
```

- The program exits when `main` ends, even if other threads are still running. Call `join` to wait for them.
- If a .NET exception is thrown, only the thread ends, and the exception is written to the standard error. `panic!` exits the whole program.
- The threads share the variables that their closures use. If a thread changes a variable while another thread is using it, the result is not predictable. Return the result from `f` instead.
- If `f` never ends, write the type of the return value, as in `|| -> () { loop { .. } }`.

## std::time

`Duration` represents a length of time.

| Function                                                        | Description                                          |
| :-------------------------------------------------------------- | :--------------------------------------------------- |
| `Duration::from_secs(n)`                                        | Creates it from seconds                              |
| `Duration::from_millis(n)`                                      | Creates it from milliseconds                         |
| `Duration::from_micros(n)`                                      | Creates it from microseconds                         |
| `Duration::from_nanos(n)`                                       | Creates it from nanoseconds                          |
| `d.as_secs()`, `d.as_millis()`, `d.as_micros()`, `d.as_nanos()` | Converts it to an integer. The fraction is discarded |
| `d.as_secs_f64()`                                               | Returns the seconds as an `f64`                      |

`Instant` represents a point in time. It is used to measure how much time has passed.

| Function               | Description                 |
| :--------------------- | :-------------------------- |
| `Instant::now()`       | The current time            |
| `a.elapsed()`          | The time from `a` until now |
| `b.duration_since(&a)` | The time from `a` to `b`    |

Both can be compared with `==`, `<` and so on. They are [`Copy`](../syntax/standard-trait.md#copy), so they are not moved.

```rust
use std::thread;
use std::time::{Duration, Instant};

fn main() {
    let start = Instant::now();
    thread::sleep(Duration::from_millis(100));
    println!(start.elapsed() >= Duration::from_millis(100));  // True
    println!(Duration::from_millis(1500).as_secs_f64());  // 1.5
}
```

## std::webview

`Window` is a window whose content is written in HTML, CSS and JavaScript. It is shown with [WebView2](https://developer.microsoft.com/microsoft-edge/webview2/), the engine of Microsoft Edge. It can be used only on Windows, and compiling a program that uses it also requires Windows.

```rust
use std::webview::Window;

fn main() {
    let mut count = 0;
    // Shows `ui/index.html`
    let mut window = Window::new("com.example.counter", include_dir!("ui"));
    window.set_title("Counter");
    window.command("add", |n: i32| {
        count += n;
        count
    });
    window.run();
}
```

A script such as `ui/main.js` calls the function with `invoke`.

```js
const { invoke } = window.adelie;

const count = await invoke("add", 1);
```

See [WebView application](../sample/webview-application.md) for a whole program.

### Window

| Function                         | Description                                                                                                                      |
| :------------------------------- | :------------------------------------------------------------------------------------------------------------------------------- |
| `Window::new(identifier, files)` | Creates a window that shows `index.html` in `files`, which is a directory embedded with [`include_dir!`](builtin.md#include_str) |
| `window.set_title(title)`        | Sets the text of the title bar                                                                                                   |
| `window.set_size(width, height)` | Sets the size of the content. The unit is a pixel at the display scale of 100%                                                   |
| `window.command(name, f)`        | Lets scripts call `f` with `invoke(name, args)`                                                                                  |
| `window.try_command(name, f)`    | Same as `command`, but `f` returns a `Result`. `Err` becomes an exception in the script                                          |
| `window.handle()`                | Returns a [`Handle`](#handle)                                                                                                    |
| `window.run()`                   | Opens the window, and waits until it is closed                                                                                   |

`identifier` is a name that no other program uses, such as `com.example.counter`. It consists of letters, digits, `-` and `.`, and must contain a `.`. The data of the page, such as `localStorage`, is saved in the directory with this name in `%LOCALAPPDATA%`.

The argument of a command can be any type that implements [`FromJson`](#stdjson), and the return value any type that implements [`ToJson`](#stdjson). To receive multiple values, use a struct. To receive nothing, write `|_: ()|`.

```rust
use std::json::FromJson;
use std::webview::Window;

#[derive(FromJson)]
struct Range { min: i32, max: i32 }

fn main() {
    let mut window = Window::new("com.example.random", include_dir!("ui"));
    // invoke("random", { min: 1, max: 6 })
    window.command("random", |range: Range| System::Random::get_Shared().Next(range.min, range.max + 1));
    // invoke("read", "a.txt")
    window.try_command("read", |path: string| std::fs::read_to_string(path));
    window.run();
}
```

- The commands run one at a time, on the thread that called `run`. The window does not respond while a command is running, so do work that takes long on another thread, and send the result with a `Handle`.
- If a .NET exception is thrown in a command, it becomes an exception in the script. `panic!` exits the program.

### Handle

`Handle` operates the window while it is open. It can be used in the commands and on other threads.

| Function                    | Description                                                                      |
| :-------------------------- | :------------------------------------------------------------------------------- |
| `handle.emit(event, value)` | Passes `value` to the functions that the page registered with `listen(event, f)` |
| `handle.close()`            | Closes the window                                                                |

They do nothing before the window is opened and after it is closed.

```rust
use std::thread;
use std::time::Duration;
use std::webview::Window;
use System::Threading::Tasks::Task;

fn main() {
    let mut window = Window::new("com.example.timer", include_dir!("ui"));
    let handle = window.handle();
    window.command("start", |seconds: i32| {
        Task::Run(|| {
            for n in 0..seconds {
                handle.emit("tick", seconds - n);
                thread::sleep(Duration::from_secs(1));
            }
            handle.emit("tick", 0);
        });
    });
    window.run();
}
```

### Functions for the page

The scripts of the page can use the following functions of `window.adelie`.

| Function             | Description                                                                                                                                                               |
| :------------------- | :------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `invoke(name, args)` | Calls the command, and returns a `Promise` of the result. It is rejected with an `Error` if the command does not exist, the type of `args` is wrong, or the command fails |
| `listen(event, f)`   | Calls `f` with the value every time `emit` is called. It returns a function that stops it                                                                                 |

### Restrictions on the page

The page can call the functions of your program, so only the files that you embedded are used, and a mistake in the page is less likely to let someone else's code run.

- Scripts and styles are read only from the embedded files. A script written directly in the HTML, such as `<script>..</script>` and `onclick=".."`, does not run. Styles and `data:` images can be written in the HTML.
- The page cannot communicate with the outside, for example with `fetch`, and it cannot open other pages. Do it in a command instead, for example with [`std::http`](#stdhttp).
- Do not show received text with `innerHTML`. Use `textContent`.
- The developer tools can be opened with F12 only when the program is run with `adelie run`.

### WebView2 Runtime

Running the program requires the WebView2 Runtime. Windows 11 includes it. If it is not installed, the program shows a message with the [download page](https://developer.microsoft.com/microsoft-edge/webview2/) and exits with the code 1. Adelie does not include it in the programs or install it.

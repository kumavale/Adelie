# WebView Application

<p align="center">
    <img src="../images/todo.png" alt="a to-do list" />
</p>

This is a to-do list whose window is written in HTML, CSS and JavaScript with [`std::webview`](../std/webview.html). It runs only on Windows. The files are in [examples/todo](https://github.com/kumavale/Adelie/tree/main/examples/todo).

```
main.ad
ui/
    index.html
    main.js
    style.css
```

`main.ad` has the list, and the commands that change it.

```rust
use std::json::{FromJson, ToJson};
use std::webview::Window;

#[derive(Clone, FromJson, ToJson)]
struct Todo {
    title: string,
    is_done: bool,
}

fn main() {
    let mut todos: Vec<Todo> = Vec::new();

    // The files in `ui` are embedded in the program
    let mut window = Window::new("com.example.todo", include_dir!("ui"));
    window.set_title("To-do list");
    window.set_size(400, 440);

    // `ui/main.js` calls these commands, and receives the values that they return
    window.command("load", |_: ()| todos.clone());
    window.try_command("add", |title: string| {
        if title.trim().is_empty() {
            return Err("write something to do");
        }
        todos.push(Todo { title: title.trim(), is_done: false });
        Ok(todos.clone())
    });
    window.try_command("toggle", |index: i32| {
        if todos.get(index).is_none() {
            return Err("the item does not exist");
        }
        todos[index].is_done = !todos[index].is_done;
        Ok(todos.clone())
    });
    window.try_command("remove", |index: i32| {
        if todos.get(index).is_none() {
            return Err("the item does not exist");
        }
        todos.remove(index);
        Ok(todos.clone())
    });

    window.run();
}
```

`ui/main.js` calls the commands and shows the result.

```js
const { invoke } = window.adelie;

const form = document.querySelector("#form");
const title = document.querySelector("#title");
const error = document.querySelector("#error");
const list = document.querySelector("#todos");

// Calls a command of `main.ad`, and shows the list that it returns
async function update(command, args) {
    try {
        show(await invoke(command, args));
        error.textContent = "";
    } catch (e) {
        error.textContent = e.message;
    }
}

function show(todos) {
    list.replaceChildren(...todos.map((todo, index) => {
        const checkbox = document.createElement("input");
        checkbox.type = "checkbox";
        checkbox.checked = todo.is_done;
        checkbox.addEventListener("change", () => update("toggle", index));

        // `textContent` does not treat the text as HTML
        const label = document.createElement("label");
        const text = document.createElement("span");
        text.textContent = todo.title;
        label.append(checkbox, text);

        const remove = document.createElement("button");
        remove.textContent = "Remove";
        remove.addEventListener("click", () => update("remove", index));

        const item = document.createElement("li");
        item.append(label, remove);
        return item;
    }));
}

form.addEventListener("submit", async event => {
    event.preventDefault();
    await update("add", title.value);
    title.value = "";
    title.focus();
});

await update("load");
```

`ui/index.html` only has the elements that the script uses. `ui/style.css` is omitted here.

```html
<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="utf-8">
    <title>To-do list</title>
    <link rel="stylesheet" href="style.css">
    <script type="module" src="main.js"></script>
</head>
<body>
    <form id="form">
        <input id="title" placeholder="What needs to be done?" autofocus>
        <button>Add</button>
    </form>
    <p id="error"></p>
    <ul id="todos"></ul>
</body>
</html>
```

- `include_dir!` embeds the files in the program, so `adelie build` creates a single `.exe` file.
- [`#[derive(FromJson, ToJson)]`](../std/json.html) converts `Todo` to a JavaScript object, such as `{ title: "Read the docs", is_done: false }`.
- All commands share `todos`, because they are [closures](../syntax/closure.md).
- The string of `Err` is the `message` of the exception in JavaScript.
- If `index` were out of range, `todos[index]` would `panic!` and the program would exit. This can happen when the button is clicked twice in a row, so the commands check it first.

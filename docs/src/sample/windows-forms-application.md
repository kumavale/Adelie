# Windows Forms Application

<p align="center">
    <img src="../images/counter.gif" alt="counter gif" />
</p>

This is a counter application that uses Windows Forms. The buttons increase and decrease the number, which is shown in green if it is positive and in red if it is negative. It runs only on Windows. You can start the `.exe` file created by `adelie build` with a double click.

Adelie does not support properties, so add the prefix `set_` or `get_` to use them. To add an event handler, use the prefix `add_`.

`.ctor()` is a special name that calls the constructor of a .NET class. See [.NET libraries](../syntax/dotnet-library.md) for the details.

```rust
use System::Drawing::{Color, ContentAlignment, Font, Point, Size};
use System::Windows::Forms::{Application, Button, Form, FormBorderStyle, Label};

enum Operation {
    Add(i32),
    Reset,
}

struct Counter {
    count: i32,
}

impl Counter {
    fn apply(&mut self, operation: Operation) {
        self.count = match operation {
            Operation::Add(n) => self.count + n,
            Operation::Reset => 0,
        };
    }

    fn color(&self) -> Color {
        match self.count {
            0 => Color::get_Black(),
            n if n < 0 => Color::get_Firebrick(),
            _ => Color::get_SeaGreen(),
        }
    }
}

fn main() {
    Application::EnableVisualStyles();

    let form = Form::.ctor();
    form.set_Text("Counter");
    form.set_ClientSize(Size::.ctor(300, 180));
    form.set_FormBorderStyle(FormBorderStyle::FixedSingle);
    form.set_MaximizeBox(false);

    let label = Label::.ctor();
    label.set_Text("0");
    label.set_TextAlign(ContentAlignment::MiddleCenter);
    label.set_Size(Size::.ctor(300, 110));
    label.set_Font(Font::.ctor("Segoe UI", 40.0));
    form.get_Controls().Add(label);

    // `update` is called by the three buttons below. All closures share `counter`
    let mut counter = Counter { count: 0 };
    let update = |operation| {
        counter.apply(operation);
        label.set_Text(counter.count.to_string());
        label.set_ForeColor(counter.color());
    };
    form.get_Controls().Add(button("-1", 15, || update(Operation::Add(-1))));
    form.get_Controls().Add(button("Reset", 110, || update(Operation::Reset)));
    form.get_Controls().Add(button("+1", 205, || update(Operation::Add(1))));

    Application::Run(form);
}

fn button(text: string, x: i32, on_click: fn()) -> Button {
    let button = Button::.ctor();
    button.set_Text(text);
    button.set_Location(Point::.ctor(x, 125));
    button.set_Size(Size::.ctor(80, 36));
    button.add_Click(|sender, e| on_click());
    button
}
```

- The operations of the buttons are represented by an [`enum`](../syntax/data-types.md) with values, and [`match`](../syntax/pattern.md) chooses what to do.
- The `button` function receives what to do when the button is clicked as a [closure](../syntax/closure.md).
- `form.get_Controls().Add(label)` passes the ownership of `label` to the form, which [disposes of](../syntax/dotnet-library.md#passing-values-to-net) its controls when it is closed. The closures can still use `label` after that.
- `Application::EnableVisualStyles()` gives the buttons and other controls the look of the current version of Windows.

# Windows Forms Application

<p align="center">
    <img src="../images/counter.gif" alt="counter gif" />
</p>

This is a counter application that uses Windows Forms. The buttons increase and decrease the number, which is shown in green if it is positive and in red if it is negative. It runs only on Windows. You can start the `.exe` file created by `adelie build` with a double click.

The controls are [created](../syntax/dotnet-library.md#creating-objects) with their properties and event handlers in `{ }`. To change a property after that, use the method with the prefix `set_`, such as `set_Text`.

```rust,no_run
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

    let label = Label {
        Text: "0",
        TextAlign: ContentAlignment::MiddleCenter,
        Size: Size(300, 110),
        Font: Font("Segoe UI", 40.0),
    };

    // `update` is called by the three buttons below. All closures share `counter`
    let mut counter = Counter { count: 0 };
    let update = |operation| {
        counter.apply(operation);
        label.set_Text(counter.count.to_string());
        label.set_ForeColor(counter.color());
    };

    let form = Form {
        Text: "Counter",
        ClientSize: Size(300, 180),
        FormBorderStyle: FormBorderStyle::FixedSingle,
        MaximizeBox: false,
        Controls: [
            label,
            button("-1", 15, || update(Operation::Add(-1))),
            button("Reset", 110, || update(Operation::Reset)),
            button("+1", 205, || update(Operation::Add(1))),
        ],
    };
    Application::Run(form);
}

fn button(text: string, x: i32, on_click: fn()) -> Button {
    Button {
        Text: text,
        Location: Point(x, 125),
        Size: Size(80, 36),
        Click: || on_click(),
    }
}
```

- The operations of the buttons are represented by an [`enum`](../syntax/data-types.md) with values, and [`match`](../syntax/pattern.md) chooses what to do.
- The `button` function receives what to do when the button is clicked as a [closure](../syntax/closure.md).
- `Controls: [label, ..]` passes the ownership of `label` to the form, which [disposes of](../syntax/dotnet-library.md#passing-values-to-net) its controls when it is closed. The closures can still use `label` after that.
- `Application::EnableVisualStyles()` gives the buttons and other controls the look of the current version of Windows.

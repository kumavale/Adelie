# Calculator

This program calculates the expressions you enter. You can use `+`, `-`, `*`, `/` and parentheses. Enter an empty line to exit.

```text
Enter an expression, or an empty line to quit
> 1 + 2 * (3 - 4)
-1
> 10 / 4
2.5
> 1 / 0
error: division by zero
> (1 + 2
error: unexpected end of the expression
```

The program does not exit when you enter an expression that cannot be calculated. The functions that can fail return the error with [`Result`](../syntax/option-result.md).

```rust,no_run
enum Error {
    Unexpected(char),
    UnexpectedEnd,
    InvalidNumber(string),
    DivisionByZero,
}

impl Display for Error {
    fn to_string(&self) -> string {
        match self {
            Error::Unexpected(c) => "unexpected `" + c.to_string() + "`",
            Error::UnexpectedEnd => "unexpected end of the expression",
            Error::InvalidNumber(text) => "invalid number `" + *text + "`",
            Error::DivisionByZero => "division by zero",
        }
    }
}

fn main() {
    println!("Enter an expression, or an empty line to quit");
    while let Some(line) = read() {
        match calculate(line) {
            Ok(value) => println!(value),
            Err(error) => println!("error: {}", error),
        }
    }
}

fn read() -> Option<string> {
    print!("> ");
    read_line!().filter(|line| !line.trim().is_empty())
}

fn calculate(text: string) -> Result<f64, Error> {
    let mut parser = Parser { chars: text.chars(), position: 0 };
    let value = parser.sum()?;
    match parser.peek() {
        Some(c) => Err(Error::Unexpected(c)),
        None => Ok(value),
    }
}

// Reads the expression from left to right, and calculates it at the same time
struct Parser {
    chars: Vec<char>,
    position: i32,
}

impl Parser {
    // sum = product { ("+" | "-") product }
    fn sum(&mut self) -> Result<f64, Error> {
        let mut value = self.product()?;
        loop {
            if self.eat('+') {
                value += self.product()?;
            } else if self.eat('-') {
                value -= self.product()?;
            } else {
                return Ok(value);
            }
        }
    }

    // product = factor { ("*" | "/") factor }
    fn product(&mut self) -> Result<f64, Error> {
        let mut value = self.factor()?;
        loop {
            if self.eat('*') {
                value *= self.factor()?;
            } else if self.eat('/') {
                let divisor = self.factor()?;
                if divisor == 0.0 {
                    return Err(Error::DivisionByZero);
                }
                value /= divisor;
            } else {
                return Ok(value);
            }
        }
    }

    // factor = number | "-" factor | "(" sum ")"
    fn factor(&mut self) -> Result<f64, Error> {
        if self.eat('-') {
            return Ok(-self.factor()?);
        }
        if self.eat('(') {
            let value = self.sum()?;
            return if self.eat(')') { Ok(value) } else { Err(self.unexpected()) };
        }
        match self.peek() {
            Some('0'..<='9' | '.') => self.number(),
            _ => Err(self.unexpected()),
        }
    }

    fn number(&mut self) -> Result<f64, Error> {
        let mut text = "";
        while let Some(c) = self.current() {
            match c {
                '0'..<='9' | '.' => text += c.to_string(),
                _ => break,
            }
            self.position += 1;
        }
        text.parse().map_err(|_| Error::InvalidNumber(text))
    }

    // Takes the next character only if it is `expected`
    fn eat(&mut self, expected: char) -> bool {
        let found = self.peek() == Some(expected);
        if found {
            self.position += 1;
        }
        found
    }

    // The next character other than spaces
    fn peek(&mut self) -> Option<char> {
        while self.current().is_some_and(|c| c.is_whitespace()) {
            self.position += 1;
        }
        self.current()
    }

    fn current(&self) -> Option<char> {
        self.chars.get(self.position)
    }

    fn unexpected(&mut self) -> Error {
        match self.peek() {
            Some(c) => Error::Unexpected(c),
            None => Error::UnexpectedEnd,
        }
    }
}

#[test]
mod tests {
    use super::calculate;

    fn check(text: string, expected: string) {
        let result = match calculate(text) {
            Ok(value) => value.to_string(),
            Err(error) => error.to_string(),
        };
        assert_eq!(result, expected);
    }

    #[test]
    fn precedence() {
        check("1 + 2 * (3 - 4)", "-1");
        check("8 - 3 - 2", "3");
        check("-(-3) * 2.5 / 3", "2.5");
    }

    #[test]
    fn errors() {
        check("1 / (2 - 2)", "division by zero");
        check("(1 + 2", "unexpected end of the expression");
        check("1.2.3", "invalid number `1.2.3`");
    }
}
```

- When an error occurs during the calculation, the functions return one after another from the one with [`?`](../syntax/option-result.md#the--operator), and finally `main` shows the error.
- The error is an [enum](../syntax/data-types.md#enum-types) whose variants have values. It implements [`Display`](../syntax/standard-trait.md#display), so it can be shown with `println!`.
- `peek` and `current` return `None` if there is no next character.
- The functions in `tests` are run with [`adelie test`](../syntax/test.md).
- `sum` calls `product`, and `product` calls `factor`. This is why `*` and `/` are calculated before `+` and `-`.

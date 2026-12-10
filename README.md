# FlowRun

Flowcharts you can run in your browser.

**[Try it online →](https://sacode387.github.io/FlowRun/)**: standalone editor examples, including a blank editor and a read-only one.

## Features

- Simple, fast flowchart editor
- Runs programs locally in your browser
- Step-by-step execution, breakpoints and a debug view of variables
- Generates equivalent source code in other languages
- Export and import programs as JSON
- Read-only mode for documentation and tutorials
- Built-in (predefined) functions
- Precise error reporting

## Language

### Data types

| Type        | Description    | Array       | Matrix        |
|-------------|----------------|-------------|---------------|
| `Integer`   | whole number   | `Integer[]` | `Integer[][]` |
| `Real`      | decimal number | `Real[]`    | `Real[][]`    |
| `String`    | text           | `String[]`  | `String[][]`  |
| `Boolean`   | true / false   | `Boolean[]` | `Boolean[][]` |

### Operators

| Operators                          | Purpose                     |
|------------------------------------|-----------------------------|
| `+` `-` `*` `/` `%`                | arithmetic                  |
| `&&` `\|\|` `!`                    | boolean logic               |
| `<` `<=` `==` `!=` `>` `>=`        | comparing numbers           |
| `==` `!=`                          | comparing non-numeric values |

Precedence follows the usual rules from mathematics, for example:

- `*` binds tighter than `+`: `2 + 2 * 2` → `2 + 4` → `6`
- `&&` binds tighter than `||`: `true || false && true` → `true || false` → `true`

### Functions

Besides `main`, you can define your own functions and call them from `main` or from each other.

Every function has a *return type*: the type of the value it returns.
A function that adds two `Integer`s, for example, returns an `Integer`.
A return type of `Void` means the function returns nothing: it just runs, for example to compute and print something.

FlowRun also ships with [predefined functions](interpreter/shared/src/main/scala/dev/sacode/flowrun/ast/PredefinedFunction.scala) that are available in every program.

## Development

See [CONTRIBUTING.md](CONTRIBUTING.md).

Written in [Scala.js](https://www.scala-js.org/); flowcharts are rendered with [d3-graphviz](https://github.com/magjac/d3-graphviz).

## License

[Apache 2.0](LICENSE)

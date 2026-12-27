# argparse API Reference

API reference and development notes. See [README.md](../README.md).

## API Reference

### add-argument

```clojure
(add-argument parser option-string & {:keys [action dest default nargs]})
```

Adds an argument specification to the parser.

**Parameters:**
- `parser` - The parser map
- `option-string` - A string or collection of strings defining the option (e.g., `"-x"` or `["-v" "--verbose"]`)
- `:dest` - Destination name as an unqualified keyword (optional, inferred from the first long alias or else the first short alias; required when that alias is only `-` or `--`)
- `:default` - Default value when the option is not provided (optional, defaults to `nil`). When options share a destination, omitting `:default` keeps the default already registered, and the last explicit default wins
- `:action` - Callable to transform the parsed value, or a zero-argument callable when `:nargs` is 0 (optional)
- `:nargs` - Non-negative integer number of arguments to consume (optional)

### parse-args

```clojure
(parse-args parser args)
(parse-args parser args initial-result)
```

Parses the given arguments according to the parser specification.

**Parameters:**
- `parser` - The parser map created with `add-argument`
- `args` - A sequence of command-line argument strings
- `initial-result` - An optional result map to use instead of the parser's defaults

**Returns:** A map of destination keywords to parsed values. Repeated options overwrite the earlier value. Option names and aliases match exactly; positional arguments, abbreviated names, and combined short flags are not supported.

**Errors:** Invalid input throws `ExceptionInfo` with a `:reason` in its data, such as `:unknown-option`, `:missing-value`, or `:unexpected-positional`.

## Development

### Running Tests

```bash
clojure -M:test
```

### Building

```bash
clojure -T:build uberjar
```

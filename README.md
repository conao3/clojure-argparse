<p align="center"><img src="docs/assets/banner.png" alt="argparse: A Clojure library that parses command-line arguments, like Python's argparse" width="880"></p>
<p align="center"><strong>A Clojure library that parses command-line arguments, like Python's argparse</strong></p>
<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/clojure-argparse" alt="License"></a> <a href="https://github.com/conao3/clojure-argparse/stargazers"><img src="https://img.shields.io/github/stars/conao3/clojure-argparse?style=flat" alt="GitHub stars"></a></p>
<p align="center"><a href="#installation">Installation</a> | <a href="#usage">Usage</a> | <a href="#api-reference">API Reference</a> | <a href="#license">License</a></p>
<h1>argparse</h1>

## Overview

clojure-argparse provides a simple and flexible way to parse command-line arguments in Clojure applications. It supports both short (`-x`) and long (`--foo`) option formats with an intuitive API that will feel familiar to developers who have used Python's argparse module.

## Features

- Short option parsing (`-x value`)
- Long options with separate or attached values (`--foo value` or `--foo=value`)
- Multiple option strings per argument (`-v`, `--verbose`)
- Custom destination keys for parsed values
- Defaults, fixed-size groups of values, and flags
- Numeric argument handling (e.g., `-x -1` is parsed correctly)
- Structured errors and function schemas for optional Malli instrumentation

## Requirements

- Clojure 1.12.0 or later

## Installation

Add the following dependency to your `deps.edn`:

```clojure
{:deps
 {io.github.conao3/clojure-argparse {:git/tag "v0.1.0" :git/sha "..."}}}
```

## Usage

### Basic Example

```clojure
(require '[argparse.core :as argparse])

;; Create a parser and add arguments
(def parser
  (-> {}
      (argparse/add-argument "-x")
      (argparse/add-argument "--foo")))

;; Parse command-line arguments
(argparse/parse-args parser ["-x" "value1" "--foo" "value2"])
;; => {:x "value1" :foo "value2"}
```

### Multiple Option Strings

You can specify multiple option strings for a single argument:

```clojure
(def parser
  (-> {}
      (argparse/add-argument ["-v" "--verbose"])))

(argparse/parse-args parser ["-v" "true"])
;; => {:verbose "true"}

(argparse/parse-args parser ["--verbose" "yes"])
;; => {:verbose "yes"}
```

### Default Values

Set default values for arguments:

```clojure
(def parser
  (-> {}
      (argparse/add-argument "-x")
      (argparse/add-argument "-y" :default 42)))

(argparse/parse-args parser [])
;; => {:x nil :y 42}
```

### Custom Destination

Override the destination key used to store the parsed value:

```clojure
(def parser
  (-> {}
      (argparse/add-argument "--baz" :dest :zabbaz)))

(argparse/parse-args parser ["--baz" "value"])
;; => {:zabbaz "value"}
```

### Numeric Arguments

Numeric values starting with a dash are handled correctly:

```clojure
(def parser
  (-> {}
      (argparse/add-argument "-x")))

(argparse/parse-args parser ["-x" "-1"])
;; => {:x "-1"}

(argparse/parse-args parser ["-x" "-2.5"])
;; => {:x "-2.5"}
```

### Attached Long Option Values

Use `--option=value` to pass a value in the same argument. This is useful when the value starts with a dash or is empty. Only the first equals sign is a separator.

```clojure
(def parser (argparse/add-argument {} "--output"))

(argparse/parse-args parser ["--output=-draft.txt"])
;; => {:output "-draft.txt"}

(argparse/parse-args parser ["--output="])
;; => {:output ""}
```

### Fixed Arity, Actions, and Flags

Omit `:nargs` for one string. Set it to a positive integer for a vector of that many strings, even when the count is one. An action can transform the string or vector before it is stored.

```clojure
(def parser
  (-> {}
      (argparse/add-argument "--count" :action parse-long)
      (argparse/add-argument "--bounds" :nargs 2 :action #(mapv parse-long %))
      (argparse/add-argument ["-v" "--verbose"] :nargs 0
                             :default false :action (constantly true))))

(argparse/parse-args parser ["--count=3" "--bounds" "-2" "5" "-v"])
;; => {:count 3, :bounds [-2 5], :verbose true}
```

With `:nargs 0`, the option takes no value. The action is called without arguments, or the parser stores an empty vector if there is no action. Defaults are stored unchanged and do not run the action.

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

## License

Copyright (c) Naoya Yamashita

This project is licensed under the terms of the Apache License 2.0.

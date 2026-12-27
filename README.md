<p align="center"><img src="docs/assets/banner.png" alt="argparse: A Clojure library that parses command-line arguments, like Python's argparse" width="880"></p>
<p align="center"><strong>A Clojure library that parses command-line arguments, like Python's argparse</strong></p>
<p align="center"><a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/clojure-argparse" alt="License"></a> <a href="https://github.com/conao3/clojure-argparse/stargazers"><img src="https://img.shields.io/github/stars/conao3/clojure-argparse?style=flat" alt="GitHub stars"></a></p>
<p align="center"><a href="#quick-start">Quick Start</a> | <a href="#example">Example</a> | <a href="#capabilities">Capabilities</a> | <a href="#documentation">Documentation</a> | <a href="#license">License</a></p>

Writing ad-hoc CLI argument loops in Clojure quickly runs into edge cases around flag aliases, `--opt=val` syntax, arities, and negative numbers. `argparse` brings Python `argparse`-style argument definitions and parsing to Clojure with structured `ExceptionInfo` errors.

## Quick Start

Add `clojure-argparse` to your `deps.edn` via a local checkout or a pinned Git SHA:

```edn
{:deps
 {com.conao3/argparse {:local/root "/path/to/clojure-argparse"}}}
```

Or reference the repository directly by commit SHA:

```edn
{:deps
 {com.conao3/argparse
  {:git/url "https://github.com/conao3/clojure-argparse.git"
   :git/sha "<commit-sha>"}}}
```

## Example

Define arguments with `add-argument` and parse a CLI vector with `parse-args`:

```clojure
(require '[conao3.argparse :as argparse])

(def parser
  (-> (argparse/make-parser)
      (argparse/add-argument ["-v" "--verbose"] {:nargs 0 :default false})
      (argparse/add-argument ["-x" "--offset"] {:dest :offset :default "0"})
      (argparse/add-argument ["file"])))

(argparse/parse-args parser ["-v" "-x" "-1" "input.txt"])
;; => {:verbose true, :offset "-1", :file "input.txt"}
```

Invalid arguments throw an `ExceptionInfo` whose `ex-data` map includes a `:reason` key for programmatic handling.

## Capabilities

- **Short and long options**: Supports `-f`, `--flag`, `--opt=val`, and multiple aliases per option.
- **Flexible arities and defaults**: Configures `:dest`, `:default`, and `:nargs` (including `:nargs 0` boolean flags).
- **Negative numbers**: Parses values like `-x -1` cleanly without confusing negative numbers for flags.
- **Structured errors**: Signals parse failures with `ExceptionInfo` containing a `:reason` key.

## Documentation

See [docs/api.md](docs/api.md) for the complete API reference.

## License

Apache-2.0. See [LICENSE](LICENSE) for details. Copyright (c) conao3.

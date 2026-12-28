# mutsu

A Raku (Perl 6) interpreter written in Rust, using a bytecode VM architecture.

mutsu parses Raku source into an AST, compiles it to bytecode, and executes it on a custom VM. It is under active development and improving rapidly, but is **not yet suitable for production use**.

**https://tokuhirom.github.io/mutsu/** (English / 日本語) introduces the project and
the language, with the [manual](https://tokuhirom.github.io/mutsu/manual.html) (installing
and running mutsu, the module search path, `mzef`, compatibility), a
[hands-on Raku tutorial](https://tokuhirom.github.io/mutsu/tutorial.html)
and a [playground](https://tokuhirom.github.io/mutsu/playground.html). Everything on
it runs locally as WebAssembly — the site is running mutsu itself.

To add an editable Raku example to another web page, use the npm package's
drop-in `<mutsu-code>` component, or call the WebAssembly API directly. See
[Run mutsu in a browser](docs/browser-embedding.md) for copy-and-paste examples.

## Install

### With [mise](https://mise.jdx.dev/) (recommended)

Prebuilt binaries are published to GitHub Releases. mise installs them and puts
**both** the `mutsu` interpreter and the bundled `mzef` package manager on your
PATH:

```bash
mise use -g github:tokuhirom/mutsu       # latest release
# or pin a version:
mise use -g github:tokuhirom/mutsu@2.1.0

mutsu -e 'say "Hello, World!"'
mzef --version                            # the bundled Zef package manager
```

The release archive is self-contained: `bin/mutsu`, `bin/mzef`, and the
vendored Zef tree at `share/mutsu/zef`. `mzef` is a thin shim that runs the
bundled Zef under `mutsu`, so `mzef install <dist>` works out of the box with no
extra setup. Every release publishes all four targets: Linux x64/arm64 and macOS
x64/arm64.

### With Docker

A prebuilt image (interpreter + bundled `mzef`) is published to GHCR. It carries
both `mutsu` and `mzef`, so nothing else is needed.

```bash
# Interactive Raku REPL (needs -it):
docker run --rm -it ghcr.io/tokuhirom/mutsu

# Run a one-liner:
docker run --rm ghcr.io/tokuhirom/mutsu mutsu -e 'say (^10).sum'

# Run a script from the current directory (mount it read-only):
docker run --rm -v "$PWD:/work:ro" ghcr.io/tokuhirom/mutsu mutsu hello.raku

# Use the bundled package manager:
docker run --rm ghcr.io/tokuhirom/mutsu mzef --version
docker run --rm ghcr.io/tokuhirom/mutsu mzef info JSON::Fast
```

`mzef install` writes into a per-`$HOME` site repository. To keep installed
modules across runs, mount a named volume at `$HOME` (the image runs as `root`,
so `$HOME` is `/root`) and reuse it:

```bash
docker run --rm -v mutsu-home:/root ghcr.io/tokuhirom/mutsu mzef install JSON::OptIn
docker run --rm -v mutsu-home:/root ghcr.io/tokuhirom/mutsu \
    mutsu -e 'use JSON::OptIn; say "loaded"'
```

Pin a version with a tag (`ghcr.io/tokuhirom/mutsu:2.1.0`); `:latest` tracks the
newest release. Images are built from release tags only, so there is no
development-branch tag.

The image is a **two-stage build**: a `rust:1.100-bookworm` **builder** stage
compiles the binaries, and the shipped `debian:bookworm-slim` **runtime** stage
carries only the `mutsu`/`mzef` binaries, the bundled zef tree, and zef's
shell-out tools (`curl`/`git`/`tar`/`unzip`) — no Rust toolchain or source. Build
it yourself with `docker build -t mutsu .`.

### With npm (WebAssembly)

The same interpreter is published as a WebAssembly package for browsers and
Node.js:

```bash
npm install @tokuhirom/mutsu
```

See [Run mutsu in a browser](docs/browser-embedding.md) for the `<mutsu-code>`
component and the JavaScript API.

### As a Rust library

From 2.0 on, the interpreter is also published to crates.io, at the same version
as the binaries. Add `mutsu` and use its `embed` module:

```bash
cargo add mutsu --features native,jit
```

```rust
use mutsu::embed::{Raku, RakuValue};

let mut raku = Raku::builder().build();
let out = raku.run("sub double($x) { $x * 2 }; say double(21)").unwrap();
assert_eq!(out.stdout, "42\n");
let v = raku.call("double", &[RakuValue::Int(5)]).unwrap();
assert_eq!(v, RakuValue::Int(10));
```

`mutsu::embed` is the only part of the crate that follows semver. The other
published crates, `mutsu-syntax` (the parser), `mutsu-core` and `mutsu-compiler`,
are implementation details of `mutsu`. The crates do not install the `mutsu`
command; use one of the methods above for that. To embed mutsu in a C program,
see [docs/embedding-c.md](docs/embedding-c.md).

### From source

```bash
cargo build --release
./target/release/mutsu -e 'say "Hello, World!"'
```

This builds `mutsu` and `mzef`. The language server for editors, `mutsu-lsp`, is
built from source with `cargo build --release -p mutsu-lsp` (see
[docs/language-server.md](docs/language-server.md)); it is not in the release
archives.

## Quick Start

```bash
cargo build --release
./target/release/mutsu -e 'say "Hello, World!"'
./target/release/mutsu script.raku
```

For interactive use:

```bash
./target/release/mutsu --repl
```

## Status

<!-- roast-compat:begin (generated by scripts/roast-compat.py readme) -->
mutsu passes **1,425 of the 1,425** test files Rakudo runs from
the official [Roast](https://github.com/Raku/roast) spec suite
(`roast/spectest.data`, with the `#?rakudo` fudge applied; a file counts
only if every assertion it does not skip passes). The definition, and how
it compares with other implementations' figures, is in
[docs/roast-compatibility.md](docs/roast-compatibility.md).
A full run of the suite on 2026-12-24 passed **198,164 of 198,522**
subtests (`HISTORY.tsv`).
<!-- roast-compat:end -->

Roast measures the language against its spec. The other question — *does the
module I actually use work?* — is measured by running each distribution's own
test suite under both rakudo and mutsu and comparing the two. rakudo is the
denominator throughout: a test rakudo also fails is not counted against mutsu.
As of 2026-12-26:

| Index | Distributions | Graded against rakudo | Pass every test file rakudo passes |
| --- | --- | --- | --- |
| [zef ecosystem](https://raku.land/) | 1,736 | 1,371 | **1,371 (100%)** |
| Raku Ecosystem Archive, distributions not in zef | 907 | 570 | **570 (100%)** |

The rest have no rakudo baseline: rakudo itself fails or cannot load them on the
test machine, a dependency is missing, or they are out of scope. Two lists are
kept out of the figures, each entry with its reason: distributions that depend on
rakudo or MoarVM internals (for example the `MoarVM::` namespace; 17 in the zef
index) in [`ecosystem/exclude.txt`](ecosystem/exclude.txt), and single test files
(13 in the zef index) whose pass on rakudo rests on an implementation artefact or
a race, in [`ecosystem/accepted-divergences.toml`](ecosystem/accepted-divergences.toml).

Look up a particular distribution on the [ecosystem
page](https://tokuhirom.github.io/mutsu/ecosystem.html). The per-distribution
records are on the [`ecosystem-data`](https://github.com/tokuhirom/mutsu/tree/ecosystem-data/ecosystem)
branch, the metric over time is in
[`history.tsv`](https://github.com/tokuhirom/mutsu/blob/ecosystem-data/ecosystem/history.tsv)
and its chart [`history.svg`](https://github.com/tokuhirom/mutsu/blob/ecosystem-data/ecosystem/history.svg),
and the method is in [docs/ecosystem-parity.md](docs/ecosystem-parity.md).

### Implementation

- **Bytecode VM with a JIT.** Source is parsed, compiled to bytecode and run on
  mutsu's own VM. The JIT, NaN-boxed values and the cycle collector are on by
  default ([ADR-0001](docs/adr/0001-gc-strategy-and-phasing.md)).
- **RakuAST.** `.AST` gives a program's RakuAST tree, and `EVAL` runs one.
- **Concurrency.** `start`, `Promise`, `Supply`/`react`/`whenever`, `Channel` and
  `Thread` run on real OS threads. Memory safety under concurrency follows
  rakudo's model ([ADR-12814](docs/adr/12814-concurrency-memory-safety-follows-rakudo.md)).
- **NativeCall.** `use NativeCall` loads the upstream module itself, through its
  backend-neutral path, on a libffi-based FFI
  ([ADR-11203](docs/adr/11203-nativecall-runs-upstream-via-the-backend-neutral-path.md)).
- **Precompilation.** A loaded module's compiled bytecode is cached per user
  ([ADR-11756](docs/adr/11756-compiled-bytecode-precompilation.md)). Replaying a
  module's recorded BEGIN-time state instead of re-running it is landing in slices
  ([ADR-18012](docs/adr/18012-precompiled-modules-replay-recorded-begin-time-state.md)).
- **Modules and `mzef`.** `mzef` is the upstream Zef package manager, vendored and
  run unmodified on mutsu.
- **Batteries.** mutsu bundles a standard library of ecosystem modules, and runs
  each one as the real upstream module, verbatim
  ([BATTERIES.md](BATTERIES.md), [ADR-0096](docs/adr/0096-batteries-adoption-policy.md)).
- **WebAssembly.** The interpreter builds for wasm32; the site's playground and the
  npm package run it.

## What Works

### Variables and Basic Types

Int, Str, Rat, Num, Complex, Bool, Array, Hash, Range, Set, Bag, and Mix are all supported.

```raku
my $name = "Alice";
my @numbers = 1, 2, 3;
my %ages = alice => 30, bob => 25;
my $ratio = 3/7;            # Rat: 0.428571
my $z = 2+3i;               # Complex
my $set = set <a b c>;
say "b" (elem) $set;        # True
```

### Control Flow

if/elsif/else, for, while, loop, given/when, unless, with/without, and repeat are supported.

```raku
for 1..5 -> $i { print "$i " }  # 1 2 3 4 5

given 42 {
    when 0..10   { say "small"  }
    when 11..100 { say "medium" }
    default      { say "big"    }
}
```

### Subs, Multi Dispatch, and Signatures

```raku
sub greet(Str $name) { say "Hello, $name!" }
greet("World");

multi sub fizz(Int $n where * %% 15) { "FizzBuzz" }
multi sub fizz(Int $n where * %% 3)  { "Fizz" }
multi sub fizz(Int $n where * %% 5)  { "Buzz" }
multi sub fizz(Int $n)               { $n }
say fizz(15);  # FizzBuzz
```

### Classes, Roles, and Inheritance

```raku
role Greetable {
    method greet() { say "Hello, I am {self.name}" }
}

class Person does Greetable {
    has $.name;
}

Person.new(name => "Alice").greet;  # Hello, I am Alice

class Animal { has $.name }
class Dog is Animal {
    method speak() { say "{self.name} says Woof!" }
}
Dog.new(name => "Rex").speak;       # Rex says Woof!
```

### Grammars and Regex

```raku
grammar CSV {
    token TOP  { <line>+ % "\n" }
    token line { <cell>+ % ","  }
    token cell { <-[,\n]>*      }
}
say CSV.parse("a,b,c").so;  # True

if "Hello123" ~~ /(\w+)(\d+)/ {
    say ~$0;  # Hello12
    say ~$1;  # 3
}
```

### Functional Programming

map, grep, reduce, sort, gather/take, sequences, and junctions.

```raku
say (1..10).grep(*.is-prime);           # (2 3 5 7)
say [+] 1..100;                         # 5050
say (1, 1, *+* ... *)[^10];            # (1 1 2 3 5 8 13 21 34 55)
say gather { for 1..10 { take $_ if $_ %% 3 } }.list;  # (3 6 9)
```

### Exception Handling

```raku
try {
    die "something went wrong";
    CATCH { default { say "Caught: {.message}" } }
}
```

### Promises

```raku
my $p = start { sleep 0.1; 42 };
say await $p;  # 42
```

### Enums and Subset Types

```raku
enum Color <Red Green Blue>;
say Red;            # Red
say Green.value;    # 1

subset Positive of Int where * > 0;
my Positive $x = 5;
```

### File I/O

```raku
spurt "output.txt", "Hello from mutsu!\n";
say slurp "output.txt";
```

### MAIN Sub for CLI Tools

Define a `MAIN` sub to get automatic argument parsing and usage messages:

```raku
# greet.raku
sub MAIN(Str $name) {
    say "Hello, $name!";
}
```

```
$ mutsu greet.raku World
Hello, World!
$ mutsu greet.raku
Usage:
  greet.raku <name>
```

### And More

- Phasers (BEGIN, INIT, ENTER, LEAVE, FIRST, NEXT, LAST, etc.)
- String methods (uc, lc, tc, split, join, chars, etc.)
- Module loading (`use`)
- Proc::Async for external processes
- Complex number arithmetic
- Set, Bag, Mix operations
- Junctions (any, all, one, none)

## Known Limitations

- **Not yet production-ready.** mutsu is under active development; expect gaps
  and behaviour changes between releases.
- **15 Roast files are left out.** They are not among the 1,425 files Rakudo
  runs: rakudo fails them too, they have no reference answer, or they contain
  deliberate failures. Each one and its reason is listed in
  [docs/roast-compatibility.md](docs/roast-compatibility.md#non-whitelisted-roast-files-and-why).
- **Some differences from rakudo are intentional.** Where mutsu deliberately
  behaves differently (for example, it reports itself as `mutsu`, not as MoarVM),
  [docs/rakudo-divergences.md](docs/rakudo-divergences.md) lists the known
  intentional differences from rakudo and the reason for each.

The [manual](https://tokuhirom.github.io/mutsu/manual.html#compat) keeps the current
account of what works and what does not.

## Building

```bash
cargo build              # Debug build
cargo build --release    # Optimized build
make test                # Cargo tests + the TAP suite under t/ (release build)
make roast               # Whitelisted official Raku spec (Roast) tests
```

## Requirements

- Rust 1.100.0+ (edition 2024)
- A C compiler (for the vendored libffi that NativeCall links)

## Architecture

```
Source -> Parser -> Compiler -> VM -> Output
```

mutsu uses a bytecode VM architecture. Source code is parsed into an AST, compiled to bytecode (`OpCode` instructions), and executed by the VM. Each stage is its own crate:

| Crate | What it holds |
| --- | --- |
| `crates/mutsu-syntax/` | The parser, the AST and RakuAST |
| `crates/mutsu-core/` | Values, the garbage collector, environments and the bytecode format |
| `crates/mutsu-compiler/` | The compiler from AST to bytecode |
| `src/` (`mutsu`) | The VM, the runtime, the built-in methods and the `embed` API |
| `crates/mutsu-cli/` | The `mutsu` and `mzef` commands |

The WebAssembly build, the C ABI and the language server are in `crates/mutsu-wasm/`, `crates/mutsu-capi/` and `crates/mutsu-lsp/`. See [docs/architecture.md](docs/architecture.md) for the module map.

## Contributing

See [AGENTS.md](AGENTS.md) for development conventions, architecture details, and working agreements. See [PLAN.md](PLAN.md) for the project roadmap.

## Acknowledgments

Thank you to everyone who has sent a pull request or reported an issue:

- Pull requests: [ab5tract](https://github.com/ab5tract), [grondilu](https://github.com/grondilu), [kfly8](https://github.com/kfly8), [moznion](https://github.com/moznion)
- Issue reports: [antononcube](https://github.com/antononcube), [finanalyst](https://github.com/finanalyst), [grondilu](https://github.com/grondilu), [kfly8](https://github.com/kfly8), [moznion](https://github.com/moznion), [Offizin](https://github.com/Offizin), [ugexe](https://github.com/ugexe)

## License

mutsu is licensed under the **Artistic License 2.0** — see [LICENSE](LICENSE).
That covers mutsu's own code (`src/`, `crates/`, `t/`, `docs/`, `benchmarks/`, `site/`, ...).

This repository also contains a number of **vendored third-party trees, each of
which keeps its own license**. They are not covered by mutsu's LICENSE:

| Path | What it is | License |
| --- | --- | --- |
| `vendor/zef/` | Upstream [Zef](https://github.com/ugexe/zef) package manager, shipped with mutsu as `share/mutsu/zef` | Artistic-2.0 — [`vendor/zef/LICENSE`](vendor/zef/LICENSE) |
| `modules/*/` | The 42 bundled libraries, shipped as `share/mutsu/modules` | Each keeps its own — see the table below |
| `vendor/rakudo/` | Rakudo's `RakuAST::Deparse` and its highlighter | Artistic-2.0 |
| `roast/` | Official Raku spec test suite (development only, not shipped) | Artistic-2.0 — `roast/LICENSE` |
| `roast/3rdparty/Unicode/` | Unicode data files used by roast | Unicode License Agreement — `roast/3rdparty/Unicode/LICENSE` |
| `roast/3rdparty/wikipedia/` | Wikipedia text used by roast | CC BY-SA 3.0 — `roast/3rdparty/wikipedia/LICENSE` |
| `raku-doc/` | Raku documentation (development only, not shipped) | Artistic-2.0 — `raku-doc/LICENSE` |
| `old-design-docs/` | Original Raku design documents (development only, not shipped) | Artistic-2.0 — `old-design-docs/LICENSE` |

The bundled libraries, by license (a library's own `LICENSE` file or `META6.json`
is authoritative; versions and upstream links are on the [bundled-libraries
page](https://tokuhirom.github.io/mutsu/batteries.html)):

| License | Libraries |
| --- | --- |
| Artistic-2.0 | `Base64`, `CBOR::Simple`, `Cro::Core`, `Cro::HTTP`, `Cro::TLS`, `Crypt::Random`, `Digest`, `File::Directory::Tree`, `File::Temp`, `HTTP::HPACK`, `HTTP::Status`, `if`, `IO::Path::ChildSecure`, `IO::Socket::Async::SSL`, `JSON::Fast`, `JSON::Tiny`, `Log::Timeline`, `MIME::Base64`, `NativeHelpers::Blob`, `NativeLibs`, `OO::Monitors`, `Rakudo-Core`, `Slang::Tuxic`, `Slangify`, `Template::Mustache`, `Test::Util::ServerPort`, `Text::CSV`, `TinyFloats`, `URI`, `XML`, `YAMLish` |
| MIT | `DateTime::Parse`, `Digest::HMAC`, `HTTP::UserAgent`, `IO::Socket::SSL`, `JSON::JWT`, `OpenSSL`, `Terminal::ANSI`, `UUID` |
| BSD-2-Clause | `DBIish` |
| Artistic-1.0-Perl | `Log::Async` |
| Not stated upstream; [clarification requested](https://github.com/sergot/perl6-encode/issues/17) | `Encode` |

The vendored trees are read-only mirrors pinned in `vendor.lock` and refreshed
only via `scripts/update-vendor.sh` (see [docs/vendoring.md](docs/vendoring.md)).

## Links

- [Raku documentation](https://docs.raku.org/)
- [Roast (official Raku test suite)](https://github.com/Raku/roast)
- [The mutsu site](https://tokuhirom.github.io/mutsu/) — Raku introduction, tutorial and playground (source in `site/`)
- [Known intentional differences from rakudo](docs/rakudo-divergences.md)
- [Raptor](https://github.com/xyzzyapps/raptor) — a Perl5 subset of Raku in Go, on top of MoarVM
- [Raku++ (rakupp)](https://github.com/ash/rakupp) — a Raku interpreter and compiler written from scratch in C++17, validated against Roast

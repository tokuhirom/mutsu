# More BEGINs run at parse time: literal EVALs, handed-out containers, nested values

Further shapes of `BEGIN` now run when the parser reaches them, against the
unit pad (ADR-20414):

- **An `EVAL` of literal text reaches only what the text names.** Before,
  every `EVAL` needed the whole unit pad. Each unit variable had to be a pad
  container and each unit routine installable, or the `BEGIN` waited for the
  BEGIN-time prologue. Now the scan reads the text. It binds the pad entries
  the text names and installs the routines the text calls. It also runs when
  the unit declared something the pad does not hold, as long as the text does
  not name it. Only an unreadable or symbolic `EVAL` still needs the whole
  pad.
- **A value-form `BEGIN` that ends with one of the unit's variables**
  (`my $r := BEGIN { $x }`) hands out that variable's pad container, which
  the unit adopts. It is the same container a run-time write to `$x` later
  changes (ADR-19885).
- **A value-form `BEGIN` in a block** runs through the loader's nested path,
  as a statement-form one there does.
- **A bare `BEGIN my @a` / `BEGIN my %h` with no initializer** declares the
  aggregate at parse time.

```raku
sub helper(Str $c) { run $*EXECUTABLE, '-e', $c }   # not installable at parse time
my $v = BEGIN EVAL q[10 + 1];                         # runs at parse time: 11
my $x = 1;
my $r := BEGIN { $x };
$x = 9;
say $r;                                               # 9
```

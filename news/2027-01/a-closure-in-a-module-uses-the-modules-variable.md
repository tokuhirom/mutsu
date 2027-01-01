# A closure in a module's routine uses the module's variable, not the program's

```raku
# CLQ.rakumod
unit module CLQ;
my $n = 100;
sub inc is export { my &f = { $n++ }; f(); f(); $n }
```

```raku
use CLQ;
my $n = 1;
my &q = { $n++ };
say inc(), " ", $n;    # 102 1, was 100 3
```

Once the program had its own `$n` in a closure, a closure made by a routine of
the module read and changed that one. This held for blocks, `.map` blocks,
anonymous subs, strings in blocks and defaults of parameters. A closure takes
the variable from where the routine itself reads it now (#26036).

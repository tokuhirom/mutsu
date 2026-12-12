# A sunk `$s.Seq;` or `$s<>;` pulls the Seq

A statement whose value is a `Seq` stripped of its scalar container is now
sunk the way rakudo sinks it, running the Seq's iterator to the end:

```raku
class C does Iterator { has $.p is rw = 0; method pull-one { ++$!p > 3 ?? IterationEnd !! $!p } }
my $i = C.new; my $s = Seq.new($i); $s.Seq; say $i.p   # 4, was 0
```

`my $s = SEQ` marks the shared Seq body itemized, and the statement sink never
forces an itemized body (`$s;` stays unpulled, as in rakudo). A method that
answers its own decontainerized receiver (`Seq.Seq`), and the zen slice
`$s<>`, hand back the same body bare, though. The call site saw the receiver
and sees the answer, so when the next opcode is the statement's sink it pulls
the body itself (#21448). A method that hands back an attribute container
(`method get { $!s }`) is still not sunk.

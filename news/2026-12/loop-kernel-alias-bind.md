# `my $y := $i` in a loop that also changes `$i` stays in the loop kernel

A loop whose body bound a name to another scalar (`my $y := $i`, `$x := $i`) and also read or
wrote that scalar (`$i = $i + 1`) left the native loop kernel: the kernel could run such a bind
once per run only while neither name was used elsewhere in the body. The kernel now reads the
bound name from its source's lane when the body only reads the bound name, after the bind, and
the bind comes before any branch of the body. After the loop both names hold the one container,
so the source's final value is visible through either.

On a profiling build (callgrind slope per iteration), `my $y := $i; $x = $y; $i = $i + 1` went
from 3.7k to 33 instructions and `$x := $i; $i = $i + 1` from 2.4k to 35 (#22399).

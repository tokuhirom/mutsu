# `my @a = $x` keeps a `$`-held Slip as one element

A one-argument Array assignment keeps an itemized value whole: `my $a = [1, 2]; my @b = $a` is `[[1, 2],]`. The same holds for a Slip held in a `$` container. In rakudo, `my $x = slip(1, 2); my @a = $x` is `[slip(1, 2),]`, one element.

mutsu flattened it into `[1, 2]` (#20025). The `@`-assignment now stores an itemized Slip as the array's single element, and an Array's `.raku` gives a sole Slip element the trailing comma rakudo writes for any Iterable one. A bare Slip (`my @a = slip(1, 2)`) and a `$`-held one among several items (`my @a = 0, $x`) flatten as before.

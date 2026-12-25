# Loops whose iteration leaves its loop kernel after it has pushed or counted
# (#23932). `$p` outgrows a native integer, which is what makes it leave; the
# iteration then runs again from its start. Run by
# t/control/loop-kernel-rerun-steps.t.
my @words = (|<a b c d>) xx 50;

{ my @a; my $p = 1; for ^200 -> $i { @a.push($i); $p = $p * 3 if $i > 50 }; say "push=@a[]" }
{ my @a; my $p = 1; for ^200 -> $i { @a.push($i); @a.push($i + 1000); $p = $p * 3 if $i > 50 }; say "push-twice=@a[]" }
{ my (@a, @b); my $p = 1; for ^200 -> $i { @a.push($i); @b.push(-$i); @a.push(7); $p = $p * 3 if $i > 50 }; say "two-arrays=@a[] | @b[]" }
{ my @a; my $p = 1; my $x = 0.5e0; for ^200 -> $i { $x = $x + 1e0; @a.push($x); $p = $p * 3 if $i > 50 }; say "push-num=@a[]" }
{ my @a; my $p = 1; my $i = 0; while $i < 200 { @a.push($i); $p = $p * 3 if $i > 50; $i++ }; say "while=@a[]" }
{ my @a; my $p = 1; loop (my $i = 0; $i < 200; $i++) { @a.push($i); $p = $p * 3 if $i > 50 }; say "cstyle=@a[]" }
{ my @a; my $p = 1; for ^60 -> $i { my $j = 0; while $j < 4 { @a.push($i * 10 + $j); $j++ }; $p = $p * 3 if $i > 20 }; say "nested=@a[]" }
{ my @a; my $p = 1; for ^3 -> $i { my $j = 0; while $j < 6000 { @a.push($j); $j++ }; $p = $p * 4611686018427387904 }; say "nested-long={@a.elems},{@a.sum}" }
{ my %h; my $p = 1; for ^200 -> $i { %h{$i}++; $p = $p * 3 if $i > 50 }; say "count-new={%h.elems},{%h.values.sum},{%h.values.max}" }
{ my %h; my $p = 1; for ^200 -> $i { %h{$i % 5}++; $p = $p * 3 if $i > 50 }; say "count-again={%h.sort.map({ .key ~ '=' ~ .value })}" }
{ my %h; my $p = 1; for ^200 -> $i { %h{$i % 5}--; $p = $p * 3 if $i > 50 }; say "count-down={%h.sort.map({ .key ~ '=' ~ .value })}" }
{ my %h; my $p = 1; for ^200 -> $i { %h{$i}++; %h{$i}--; $p = $p * 3 if $i > 50 }; say "up-and-down={%h.elems},{%h.values.sum}" }
{ my %h; my $p = 1; for ^200 -> $i { %h{$i}++; %h{$i}:delete; $p = $p * 3 if $i > 50 }; say "count-then-delete={%h.elems}" }
{ my %h; my $p = 1; for ^200 -> $i { %h{$i % 5} = $i; %h{$i % 5}++; $p = $p * 3 if $i > 50 }; say "store-then-count={%h.sort.map({ .key ~ '=' ~ .value })}" }
{ my %h; my $p = 1; for ^200 -> $i { %h{$i % 5}++; %h{$i % 5} = $i; $p = $p * 3 if $i > 50 }; say "count-then-store={%h.sort.map({ .key ~ '=' ~ .value })}" }
{ my %h; my $p = 1; for @words -> $w { %h{$w}++; $p = $p * 3 }; say "words={%h.sort.map({ .key ~ '=' ~ .value })}" }
{ my %h; my @a; my $p = 1; for ^200 -> $i { @a.push($i); %h{$i % 3}++; @a.push(-1); $p = $p * 3 if $i > 50 }; say "both=@a[] {%h.sort.map({ .key ~ '=' ~ .value })}" }

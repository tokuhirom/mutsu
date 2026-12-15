# `my @e = @a.grep(...)` in a routine no longer mints a cell per match

Since the env-free declaration lane started covering routines that hold a
closure literal (#22242), `my @e = @arr.grep(* > 5000)` inside such a routine
went through the array declaration lane, which reified the grep without first
telling it that nobody else could see its Seq. The grep then promoted every
matched source slot to a shared element cell, and the declaration immediately
decontainerized them again: one allocation and a teardown per kept element.

The lane now drops the grep's aliasing when it holds the only handle on the
Seq, as the general store already did. The repro from #22291
(`my @arr = 1..10000; my @e = @arr.grep(* > 5000)` in a sub) goes from
16.4M to 9.1M instructions under callgrind, below its level before #22242.

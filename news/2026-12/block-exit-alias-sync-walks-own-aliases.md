# A block exit re-syncs only its own chunk's aliases

When a block exits, it writes each `:=`-aliased local of its frame back to the
alias's target. To find those locals it walked the process-wide log of alias
keys, which records every sigilless alias that any loaded code ever bound. Once
a program, or a module it loaded, had bound thousands of aliases, every bare
block exit in every chunk paid for all of them. Now the exit walks whichever
list is shorter, that log or the alias keys of the chunk's own slots, and the
second one usually has a handful of entries.

`for ^5000 { { my $y = 1; $t += $y } }` used to grow from 0.021 s to 0.054 s
when another routine had bound 1,000 and then 4,000 sigilless aliases. It now
stays flat. `scripts/vm-complexity-check.sh` gains that case and a "sub holding
a use vs subs declared beside it" case for #22226.

With these two changes, every case of #9170 measures flat. The remaining
re-import cost of a `use` inside a routine body, which grows with the module's
export count rather than with the program, is tracked in #22227.

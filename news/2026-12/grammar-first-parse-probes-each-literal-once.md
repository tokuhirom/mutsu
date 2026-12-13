# A grammar's first parse probes each literal's ASCII set once

The compiled regex engine answers "does this atom accept this ASCII
character?" from a 128-bit set per atom, which it builds on first use by
asking the full atom matcher about each of the 95 characters. Every compiled
program built its own sets, so a grammar's first parse, which compiles
hundreds of programs, probed the same literals over and over: on CSS::Module's
CSS3 grammar, 759 of the 773 sets built were single literals, with 79
distinct atoms among all 773.

Literals, `.`, `\n` and `\N` depend only on the atom and the `:ignorecase`
flag, so their probed sets are now shared by every program of a thread. The
sets are still the matcher's own answers, only probed once. On the same
workload (a four-rule stylesheet, `MUTSU_JIT=off`, callgrind collecting only
inside `grammar_parse`) building the sets fell from 31.1M to 3.7M
instructions, and the first parse's one-time overhead from 220.6M to about
193M; a steady-state parse is unchanged at about 156M. This is one slice of
#17640, whose goal is not met yet.

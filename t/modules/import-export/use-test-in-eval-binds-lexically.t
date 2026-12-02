# ADR-8751: an `EVAL`'d unit's top-level `use Test` is lexical to the EVAL,
# as a block's `use` is to the block. It binds in the EVAL unit's import set
# (no registry aliases to roll back): a closure the EVAL returns keeps Test's
# routines, while a routine written outside the EVAL, and code after it, do
# not see them.
#
# This file does not `use Test` itself, so every `ok` below is the EVAL's.

sub probe { (try EVAL q[ok 1, 'probe']) // 'probe: no ok' }

my &kept = EVAL q[use Test; plan 5; -> { ok 1, 'a closure keeps the EVAL\'s ok'; is 2, 2, 'and its is' }];
kept();
EVAL q[use Test; is probe(), 'probe: no ok', 'a routine written outside the EVAL does not see ok'];
my $after = (try EVAL q[ok 1, 'after']) // 'gone';
EVAL q[use Test; is $after, 'gone', 'nor does code after the EVAL'];
{
    EVAL q[use Test; sub inner { ok 1, 'a routine the EVAL declares sees it' }; inner()];
}

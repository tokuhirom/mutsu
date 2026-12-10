use Test;

# ADR-20166 (#20166): a user `trait_mod:<is>(Variable ...)` handler runs when
# the parser finishes the declaration, as rakudo runs it while the declaring
# block compiles: between the `BEGIN`s around it, at the unit's top level and
# in a nested block alike. A nested block's variable starts each entry from the
# value the handler left. Every expectation is what rakudo prints.

plan 7;

my @log;
multi sub trait_mod:<is>(Variable $v, :$logged!) { @log.push($v.name); $v.var = 42 }

BEGIN @log.push("before-x");
my $x is logged;
BEGIN @log.push("after-x");

my @seen;
for 1..2 {
    BEGIN @log.push("before-y");
    my $y is logged;
    BEGIN @log.push("after-y");
    @seen.push($y);
    $y = 7;
}

is-deeply @log, ["before-x", '$x', "after-x", "before-y", '$y', "after-y"],
    'each handler runs between the BEGINs around its declaration';
is $x, 42, 'the top-level variable keeps what the handler set';
is-deeply @seen, [42, 42], 'a nested variable starts each entry from what the handler set';

# The handler reads what a `BEGIN` ahead of the declaration left.
my %env;
multi sub trait_mod:<is>(Variable $v, :$env!) { $v.var = %env{$v.name.substr(1)} // 'none' }
my @got;
for 1..2 {
    BEGIN { %env<a> = 'one' }
    my $a is env;
    BEGIN { %env<a> = 'two' }
    my $b is env;
    @got.push("$a/$b");
}
is-deeply @got, ['one/none', 'one/none'], 'the handler sees the state of its declaration';

{
    BEGIN { %env<c> = 'three' }
    my @c is env;
    is-deeply @c, ['three'], 'an array variable';
}

# A `BEGIN` after the declaration sees the variable as the handler left it.
multi sub trait_mod:<is>(Variable $v, :$answer!) { $v.var = 42 }
my $seen-at-begin;
{
    my $d is answer;
    BEGIN { $seen-at-begin = $d }
}
is $seen-at-begin, 42, 'a BEGIN after the declaration sees the handler\'s value';

# A handler that dies fails the compile at the declaration.
throws-like q[multi sub trait_mod:<is>(Variable $v, :$boom!) { die "boom" }; my $e is boom;],
    Exception, message => /boom/, 'a dying handler fails the compile';

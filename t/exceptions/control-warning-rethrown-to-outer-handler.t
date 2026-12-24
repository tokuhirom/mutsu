use Test;

# A warning a CONTROL block rethrows goes to the next handler outwards, and a
# handler reads the variables its block had not reached yet (#23524).

plan 11;

my @log;
{
    CONTROL { when CX::Warn { @log.push: "outer {.message}"; .resume } }
    {
        CONTROL { when CX::Warn { @log.push: 'inner'; .rethrow } }
        warn 'a';
        @log.push: 'after';
    }
    @log.push: 'end';
}
is-deeply @log, ['inner', 'outer a', 'after', 'end'], 'a rethrown warning, resumed outside';

@log = ();
sub warns {
    CONTROL { default { @log.push: 'inner'; .rethrow } }
    warn 'b';
    @log.push: 'after';
}
{
    CONTROL { default { @log.push: .^name; .resume } }
    warns;
}
is-deeply @log, ['inner', 'CX::Warn', 'after'], 'out of a sub';

@log = ();
for 1 .. 2 {
    CONTROL { default { @log.push: .^name; .rethrow } }
    next;
    @log.push: 'not reached';
}
is-deeply @log, ['CX::Next', 'CX::Next'], 'a rethrown next still ends the iteration';

my $seen;
do { die 'x'; my Int $n = 3; CATCH { default { $seen = $n } } }
ok $seen === Int, 'a typed variable not reached yet';
do { die 'x'; my $n is default(4); CATCH { default { $seen = $n } } }
is $seen, 4, 'one with a default';
do { my Int $n = 3; die 'x'; CATCH { default { $seen = $n } } }
is $seen, 3, 'one that was reached';

# The value a `where` block checks is no container it could assign to.
subset Sets of Int where { $_ = 5; True }
dies-ok { my Sets $v = 3 }, 'a subset whose block assigns to $_';
dies-ok { 3 ~~ Sets }, 'in a smartmatch';
sub f($x where { $_ = 5; True }) { $x }
dies-ok { f(3) }, 'a parameter';
my $y = 2;
dies-ok { f($y) }, 'a parameter given a variable';
is $y, 2, 'which keeps its value';

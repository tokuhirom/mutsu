use Test;

# `$*LANG` is the compiler's: defined while the program is compiled, a trait
# handler's call among that (#25232, Trait::Traced).

plan 7;

my @seen;
multi sub trait_mod:<is>(Variable:D $v, :$noted!) { @seen.push: $*LANG.defined.so }
multi sub trait_mod:<is>(Routine:D $r, :$noted!) { BEGIN my @routines; @routines.push: $*LANG.defined.so; $r.wrap(-> |c { @routines.join(',') }) }

my $x is noted = 3;
is $x, 3, 'a variable with the trait keeps its value';
is-deeply @seen, [True], 'the handler of a variable sees $*LANG';

sub f is noted { 1 }
is f, 'True', 'and that of a routine';

ok (BEGIN $*LANG.defined.so), 'a BEGIN sees it';
constant C = $*LANG.defined.so;
ok C, 'and a constant';
nok $*LANG.defined.so, 'the running program does not';

trait_mod:<is>(&f, :noted);
like f, /False $/, 'nor does the handler when the program calls it';

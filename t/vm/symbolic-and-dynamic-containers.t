use Test;

# Symbolic names no variable has, and containers reached through DYNAMIC::
# (#23496).

plan 17;

throws-like { $::('MY::nope') = 5 }, X::NoSuchSymbol, 'MY:: does not declare a variable';
throws-like { my $n = 'MY::nope'; $::($n) = 5 }, X::NoSuchSymbol, 'nor under a run-time name';
throws-like { $::('OUTER::nope') = 5 }, X::NoSuchSymbol, 'OUTER::';
throws-like { $::('UNIT::nope') = 5 }, X::NoSuchSymbol, 'UNIT::';
throws-like { @::('MY::nope') = 1, 2 }, X::NoSuchSymbol, 'an array';
throws-like { %::('MY::nope') = a => 1 }, X::NoSuchSymbol, 'a hash';

{
    my $x;
    $::('MY::x') = 5;
    is $x, 5, 'MY:: finds a variable';
    { $::('OUTER::x') = 6 }
    is $x, 6, 'OUTER:: finds a variable';
}

sub bump($x is rw) { $x++ }
my $*d = 1;
my $k = '$*d';
DYNAMIC::{$k}++;
is $*d, 2, 'DYNAMIC::{$k}++';
++DYNAMIC::{$k};
is $*d, 3, '++DYNAMIC::{$k}';
is DYNAMIC::{$k}--, 3, 'a postfix step answers the old value';
is $*d, 2, 'and steps';
bump(DYNAMIC::<$*d>);
is $*d, 3, 'DYNAMIC::<$*d> as an rw argument';
bump(DYNAMIC::{$k});
is $*d, 4, 'DYNAMIC::{$k} as an rw argument';
{
    my $r := DYNAMIC::<$*d>;
    $r = 7;
    is $*d, 7, 'binding to DYNAMIC::<$*d>';
    my $s := DYNAMIC::{$k};
    $s = 8;
    is $*d, 8, 'binding to DYNAMIC::{$k}';
}
sub deep { DYNAMIC::{$k}++ }
deep;
is $*d, 9, 'from a routine called';

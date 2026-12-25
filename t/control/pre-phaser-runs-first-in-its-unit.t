use v6;
use Test;

# A unit's `PRE` runs ahead of its `INIT` phasers, its `ENTER` phasers and its
# mainline, wherever in the source it is written.

plan 8;

my @unit;
INIT { @unit.push: 'init' }
PRE { (@unit //= []).push: 'pre'; True }
ENTER { @unit.push: 'enter' }

is @unit.join(' '), 'pre init enter', 'PRE of the program runs ahead of INIT and ENTER';

my @*LOG;
sub order(Str $code) {
    @*LOG = ();
    EVAL $code;
    @*LOG.join(' ')
}

is order('@*LOG.push("main"); PRE { @*LOG.push("pre"); True }'),
    'pre main', 'PRE written last in an EVAL runs first';
is order('@*LOG.push("main"); ENTER { @*LOG.push("enter") }; PRE { @*LOG.push("pre"); True }; 1'),
    'pre enter main', 'PRE runs ahead of an ENTER written before it';
is order('@*LOG.push("main"); PRE { @*LOG.push("one"); True }; PRE { @*LOG.push("two"); True }; 1'),
    'one two main', 'several PRE phasers keep their order';
is order('my $x = 3; PRE { @*LOG.push($x.defined); True }; @*LOG.push($x)'),
    'False 3', 'PRE sees a variable of the unit before its initializer ran';

@*LOG = ();
throws-like { EVAL '@*LOG.push("main"); PRE { False }' }, X::Phaser::PrePost,
    'a PRE that fails throws';
is @*LOG.elems, 0, '... before the mainline ran';

is-deeply (EVAL 'my $x = 3; PRE { True }'), Nil, 'a unit that ends in a PRE has no value';

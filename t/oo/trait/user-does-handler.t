use Test;

# A program's own `trait_mod:<does>` takes the `does TYPE` of any declaration.

plan 23;

my class Tag { }
my role Plain { method hi { 'hi' } }
my role Taken { method lost { 'lost' } }
my @log;

multi sub trait_mod:<does>(Variable:D $v, Tag) { @log.push: 'variable ' ~ $v.name }
multi sub trait_mod:<does>(Routine:D $r, Tag) { @log.push: 'routine ' ~ $r.name }
multi sub trait_mod:<does>(Parameter:D $p, Tag) { @log.push: 'parameter ' ~ $p.name }
multi sub trait_mod:<does>(Attribute:D $a, Tag) { @log.push: 'attribute ' ~ $a.name }
multi sub trait_mod:<does>(Mu:U $t, Tag) { @log.push: 'type ' ~ $t.^name }
multi sub trait_mod:<does>(Mu:U $t, Taken) { @log.push: 'taken ' ~ $t.^name }

sub logged(@expected, $what) {
    is-deeply @log.sort.List, @expected.sort.List, $what;
    @log = ();
}

# What ran while the file was compiled comes first.
{
    my %seen = @log.map(* => 1);
    @log = ();
    ok %seen<routine named>, 'a sub';
    ok %seen<parameter $arg>, 'a parameter';
    ok %seen<routine method>, 'a method';
    ok %seen<attribute $!attr>, 'an attribute';
    ok %seen<type Classy>, 'a class';
    ok %seen<type Roley>, 'a role';
    ok %seen<type Also>, '`also does`';
    ok %seen<taken WithRole>, 'a class that does a role a candidate asks for';
}
sub named($arg does Tag) does Tag { 7 }
class Classy does Tag { method m { 1 } }
role Roley does Tag { method m { 2 } }
class Also { also does Tag; method m { 3 } }
class WithRole does Taken { }
class Holder { has $.attr does Tag; method method() does Tag { 8 } }

is named(1), 7, 'the sub still runs';
is Holder.method, 8, 'so does the method';
is Holder.new(attr => 5).attr, 5, 'the attribute holds its value';
is (Classy, Roley, Also)».m.join, '123', 'the types are composed without the class';
nok WithRole ~~ Taken, 'a role the handler takes is not composed';
is WithRole.^roles.elems, 0, '... at all';

{
    my $out = EVAL q[
        my @seen;
        my class Seen { }
        multi sub trait_mod:<does>(Variable:D $v, Seen) { @seen.push: $v.name }
        sub g { my $x does Seen = 3; $x }
        my ($p, @q) does Seen;
        (g(), g(), @seen.sort.join(' '))
    ];
    is-deeply $out, (3, 3, '$p $x @q'), 'variables, once for each declaration';
}

# A role no candidate asks for is mixed in as ever.
class Mixed does Plain { }
is Mixed.hi, 'hi', 'a role no candidate takes';
my @list does Plain = 1, 2;
is @list.hi, 'hi', '... of an array variable';
role Inner { has @.items does Plain }
class Outer does Inner { }
is Outer.new.items.hi, 'hi', '... of an attribute of a role';

# What CORE takes.
throws-like 'my role R { }; my sub f does R { }', X::Multi::NoMatch,
    'CORE has no candidate for a routine';
throws-like 'my class C { }; my $x does C', Exception,
    message => /'C is not composable, so a variable cannot compose it'/,
    'a variable cannot do a class';
throws-like 'my class C { }; my class D { has $.x does C }', Exception,
    message => /'C is not composable, so an attribute cannot compose it'/,
    'nor can an attribute';

# `Variable.willdo`
class Watched { }
my @left;
multi sub trait_mod:<does>(Variable:D $v, Watched) {
    $v.block.add_phaser: 'LEAVE', $v.willdo: -> \var { @left.push(var + 0) };
}
for 1..3 { my $x does Watched = $_ * 10; $x += 1 }
is-deeply @left, [11, 21, 31], 'a phaser made by willdo gets the variable';

throws-like 'my class C { }; my role R does C { }', Exception,
    message => /'C is not composable, so R cannot compose it'/,
    'a role cannot do a class';

use Test;

# The topic of a .map block over an Array that an operator or a method returned is a container

plan 14;

my @out;
sub out(|c) { @out.push(c.list.map(*.gist).join); Nil }

{
    @out = ();
    my @a = 1,2,3; out @a>>.Int.map({ $_ += 1 }).List.raku; out @a;
    is @out.join('~'), '(2, 3, 4)~[1 2 3]', 'my @a = 1,2,3; say @a>>.Int.map({ $_ += 1 }).List.raku; say @a';
}

{
    @out = ();
    my @a = 1,2,3; out @a>>.Int.map({ $_ ~= "x" }).List.raku; out @a;
    is @out.join('~'), '("1x", "2x", "3x")~[1 2 3]', 'my @a = 1,2,3; say @a>>.Int.map({ $_ ~= "x" }).List.raku; say @a';
}

{
    @out = ();
    my @a = 1,2,3; out @a>>.Int.map({ .=succ }).List.raku; out @a;
    is @out.join('~'), '(2, 3, 4)~[1 2 3]', 'my @a = 1,2,3; say @a>>.Int.map({ .=succ }).List.raku; say @a';
}

{
    @out = ();
    my @a = 1,2,3; out @a>>.Int.map({ for $_ { $_ = 4 }; $_ }).List.raku; out @a;
    is @out.join('~'), '(4, 4, 4)~[1 2 3]', 'my @a = 1,2,3; say @a>>.Int.map({ for $_ { $_ = 4 }; $_ }).List.raku; say @a';
}

{
    @out = ();
    my @a = 1,2,3; out (@a >>+>> 1).map({ $_ += 1 }).List.raku; out @a;
    is @out.join('~'), '(3, 4, 5)~[1 2 3]', 'my @a = 1,2,3; say (@a >>+>> 1).map({ $_ += 1 }).List.raku; say @a';
}

{
    @out = ();
    my @a = 1,2,3; out (-«@a).map({ $_ += 1 }).List.raku; out @a;
    is @out.join('~'), '(0, -1, -2)~[1 2 3]', 'my @a = 1,2,3; say (-«@a).map({ $_ += 1 }).List.raku; say @a';
}

{
    @out = ();
    my @a = 1,2,3; out @a».self.grep({ $_ += 1 }).List.raku; out @a;
    is @out.join('~'), '(2, 3, 4)~[1 2 3]', 'my @a = 1,2,3; say @a».self.grep({ $_ += 1 }).List.raku; say @a';
}

{
    @out = ();
    my @a = 1,2,3; sub inc($x is rw) { $x++ }; out @a>>.Int.map({ inc($_); $_ }).List.raku; out @a;
    is @out.join('~'), '(2, 3, 4)~[1 2 3]', 'my @a = 1,2,3; sub inc($x is rw) { $x++ }; say @a>>.Int.map({ inc($_); $_ }).List.raku; say @a';
}

{
    @out = ();
    my class O { has @.v = 1, 2; method kv { @!v } }; my $o = O.new; $o.kv.map({ $_ *= 2 }).eager; out $o.v;
    is @out.join('~'), '[2 4]', 'my class O { has @.v = 1, 2; method kv { @!v } }; my $o = O.new; $o.kv.map({ $_ *= 2 }).eager; say $';
}

{
    @out = ();
    my class O { has @.v = 1, 2; method keys { @!v } }; my $o = O.new; $o.keys.map({ .=succ }).eager; out $o.v;
    is @out.join('~'), '[2 3]', 'my class O { has @.v = 1, 2; method keys { @!v } }; my $o = O.new; $o.keys.map({ .=succ }).eager; sa';
}

{
    @out = ();
    my class O { has @.v = 1, 2; method pick($n) { @!v } }; my $o = O.new; $o.pick(2).map({ for $_ { $_ = 4 } }).eager; out $o.v;
    is @out.join('~'), '[4 4]', 'my class O { has @.v = 1, 2; method pick($n) { @!v } }; my $o = O.new; $o.pick(2).map({ for $_ { $_ ';
}

{
    @out = ();
    my class O { has @.v = 1, 2; method batch($n) { @!v } }; my $o = O.new; $o.batch(2).grep({ $_ += 1 }).eager; out $o.v;
    is @out.join('~'), '[2 3]', 'my class O { has @.v = 1, 2; method batch($n) { @!v } }; my $o = O.new; $o.batch(2).grep({ $_ += 1 }';
}

{
    @out = ();
    my class O { has @.v = 1, 2; method invert { @!v } }; my $o = O.new; sub inc($x is rw) { $x++ }; $o.invert.map({ inc($_) }).eager; out $o.v;
    is @out.join('~'), '[2 3]', 'my class O { has @.v = 1, 2; method invert { @!v } }; my $o = O.new; sub inc($x is rw) { $x++ }; $o.';
}

{
    @out = ();
    my class O { has @.v = 1, 2; method rotor { @!v } }; my $o = O.new; out $o.rotor.first({ $_ += 1 }); out $o.v;
    is @out.join('~'), '2~[2 2]', 'my class O { has @.v = 1, 2; method rotor { @!v } }; my $o = O.new; say $o.rotor.first({ $_ += 1 });';
}

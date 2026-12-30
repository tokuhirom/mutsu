use Test;

# A `where` clause runs once for each value an attribute is given (#25682).

plan 32;

my $n;
sub runs(&code) { $n = 0; code(); $n }

{
    my class C { has $.x where { $n++; 1 } }
    is runs({ C.new }), 0, 'not for an attribute that gets no value';
    is runs({ C.new(x => 1) }), 1, 'once for an argument of new';
    is runs({ C.bless(x => 1) }), 1, 'once for an argument of bless';
    my $c = C.new(x => 1);
    is runs({ $c.clone(x => 2) }), 1, 'once for a value given to clone';
    is runs({ $c.clone }), 0, 'not for a plain clone';
}

{
    my class C { has $.x is rw where { $n++; 1 } = 5 }
    is runs({ C.new }), 1, 'once for the value of an initializer';
    is runs({ C.new(x => 1) }), 1, 'once for the argument in its place';
    is runs({ C.new.x = 2 }), 2, 'and once for an assignment';
}

{
    my class C { has $.x where { $n++; 1 }; submethod TWEAK { } }
    is runs({ C.new(x => 1) }), 1, 'once with a TWEAK that writes nothing';
    my class D { has $.x where { $n++; 1 }; submethod TWEAK { $!x = 5 } }
    is runs({ D.new(x => 1) }), 2, 'once more for the value TWEAK assigns';
    my class E { has $.x where { $n++; 1 }; submethod BUILD(:$x) { $!x = $x } }
    is runs({ E.new(x => 1) }), 1, 'once for the value BUILD assigns';
    my class F { has $!x where { $n++; 1 }; submethod BUILD(:$!x) { } }
    is runs({ F.new(x => 1) }), 1, 'once for a parameter of BUILD';
    my class G { has $.x where { $n++; 1 } = 4; submethod BUILD { } }
    is runs({ G.new }), 1, 'once for an initializer after BUILD';
}

{
    my subset S of Int where { $n++; 1 };
    my class C { has S $.x }
    is runs({ C.new(x => 1) }), 1, 'the clause of a subset: once for an argument';
    my class D { has S $.x = 5 }
    is runs({ D.new }), 1, 'once for an initializer';
    my class E { has S $.x; submethod TWEAK { $!x = 4 } }
    is runs({ E.new(x => 1) }), 2, 'once more for the value TWEAK assigns';
    my class F { has S $.x; submethod BUILD(:$!x) { } }
    is runs({ F.new(x => 1) }), 1, 'once for a parameter of BUILD';
    my class G { has S $.x; has S $.y }
    is runs({ G.new(x => 1, y => 2) }), 2, 'once for each of two attributes';
}

{
    my class P { has $.x where { $n++; 1 } }
    my class C is P { has $.y where { $n += 10; 1 } }
    is runs({ C.new(x => 1, y => 2) }), 11, 'an inherited attribute';
    my role R { has $.x where { $n++; 1 } }
    my class D does R { }
    is runs({ D.new(x => 1) }), 1, 'an attribute of a role';
    is runs({ R.new(x => 1) }), 1, 'a role made to a class';
}

# An object that another one's construction builds is checked by itself.
{
    my subset S of Int where { $n++; 1 };
    my class In { has S $.x }
    my class Out { has S $.x; has $.in = In.new(x => 1) }
    is runs({ Out.new(x => 1) }), 2, 'the same value in an object built inside';
}

{
    my @order;
    my class C {
        has $.a where { @order.push: "a$_"; 1 };
        has $.b where { @order.push: "b$_"; 1 } = do { @order.push: 'init'; 2 };
    }
    C.new(a => 5);
    is-deeply @order, ['a5', 'init', 'b2'], 'an argument is checked before an initializer runs';
}

# Values that do not fit are refused as before.
{
    my class C { has $.x where { $n++; $_ < 5 } }
    is runs({ dies-ok { C.new(x => 9) }, 'an argument is refused' }), 1, 'after one run';
    my subset S of Int where { $n++; $_ < 5 };
    my class D { has S $.x }
    is runs({ dies-ok { D.new(x => 9) }, 'an argument is refused by a subset' }), 1, 'after one run';
    my class E { has $.x where * < 5; submethod TWEAK { $!x = 9 } }
    dies-ok { E.new(x => 1) }, 'the value TWEAK assigns';
    my class F { has S $.x; submethod TWEAK { $!x += 9 } }
    dies-ok { F.new(x => 1) }, 'the value TWEAK adds up';
    my class G { has S $.x; submethod BUILD(:$x) { $!x = $x } }
    dies-ok { G.new(x => 9) }, 'the value BUILD assigns';
    my class H { has S $.x = 9 }
    dies-ok { H.new }, 'the value of an initializer';
    lives-ok { H.new(x => 1) }, 'which an argument replaces';
}

use Test;

# A `die` that `.resume` completes has the value Nil, wherever it stands.

plan 13;

sub resumed(&code) {
    my $got = code();
    CATCH { default { .resume } }
    $got.raku
}

is resumed({ (die 'x').raku }), '"Nil"', 'in an expression';
is resumed({ (1, die('x')).raku }), '"(1, Nil)"', 'in a list';
is resumed({ my &c = { die 'x' if $_ }; c(1).raku }), '"Nil"', 'under a modifier';
is resumed({ my &c = { if $_ { die 'x' } }; c(1).raku }), '"Nil"', 'in a branch';
is resumed({ sub c { return die 'x' }; c().raku }), '"Nil"', 'as what is returned';
is resumed({ sub c($v) { $v.raku }; c(die 'x') }), '"Nil"', 'as an argument';
is resumed({ (^4).grep({ die 'x' if $_ == 1 }).List.raku }), '"()"', 'a filter that dies';
is resumed({ (^3).grep({ die 'x' }).List.raku }), '"()"', '... for every item';
is resumed({ (^3).first({ die 'x' }).raku }), '"Nil"', 'in first';
is resumed({ (^2).map({ die 'x' }).List.raku }), '"(Nil, Nil)"', 'in map';
is resumed({ (^2).map({ my $z = 1; die 'x' }).List.raku }), '"(Nil, Nil)"', '... after a declaration';
is resumed({ (^2).map(-> $v { die 'x' }).List.raku }), '"(Nil, Nil)"', '... with a parameter';
is resumed({ my Int $x = die 'x'; $x.raku }), '"Int"', 'assigned, it resets the variable';

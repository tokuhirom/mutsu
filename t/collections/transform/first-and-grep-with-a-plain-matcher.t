use Test;

# `.first` and `.grep` with a number, a string or a type instead of a block.

plan 24;

my class Even { method ACCEPTS($x) { $x %% 2 } }
my subset Big of Int where * > 3;
my @a = 1, 5, '5', 2;
my @none;

for 1, 2 -> $round {
    is-deeply @a.first(5), 5, "round $round: .first of a number";
    is-deeply @a.grep(5).List, (5, '5'), "round $round: .grep of a number";
    is-deeply @a.first('5'), 5, "round $round: .first of a string";
    is-deeply @a.first(Str), '5', "round $round: .first of a type";
    is-deeply @a.grep(Int).List, (1, 5, 2), "round $round: .grep of a type";
    is-deeply @a.grep(Big).List, (5,), "round $round: .grep of a subset";
    is-deeply @a.first(Even), 2, "round $round: .first of a class with its own ACCEPTS";
    is-deeply @none.first(5), Nil, "round $round: .first of an empty array";
}

throws-like { @a.first(True) }, X::Match::Bool, 'a Bool is no matcher for .first';
throws-like { @a.grep(False) }, X::Match::Bool, 'a Bool is no matcher for .grep';
is-deeply @a.first(1|2), 1, 'a Junction is matched as one';
is @a.first(/5/, :k), 1, 'a regex';

{
    my @b = 1, 5, 2;
    $_ = 9 for @b.grep(Big);
    is-deeply @b, [1, 9, 2], 'the elements .grep answers are the containers of the array';
    my $seen := @b.first(9);
    $seen = 7;
    is-deeply @b, [1, 7, 2], 'so is the one .first answers';
    my $lazy = @b.grep(7);
    @b[0] = 7;
    is $lazy.elems, 2, '.grep reads the array when it is iterated';
}

{
    my role Own { method first(|) { 'own' } }
    my @c = 1, 5;
    @c does Own;
    is @c.first(5), 'own', 'a role\'s own .first';
}

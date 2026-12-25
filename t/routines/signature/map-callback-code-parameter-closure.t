use Test;

# A closure created in a `.map`, `.grep` or `.first` callback keeps the
# callback's `&` parameter after the callback returned (#23719).

plan 11;

my @subs = { 5 }, { 6 };
is-deeply @subs.map(-> &f { -> { f() } })».().List, (5, 6), 'a call';
is-deeply @subs.map(-> &f { -> { &f } })».()».().List, (5, 6), 'the code value';
is-deeply @subs.map(-> &f { -> { &f.() } })».().List, (5, 6), 'a call of the value';
is-deeply @subs.map(-> &f { sub { f() } })».().List, (5, 6), 'an anonymous sub';
is-deeply @subs.map(-> &f { (1, 2).map({ f() + $_ }).List }).List, ((6, 7), (7, 8)), 'an inner map read at once';
is @subs.map(-> &f { (1, 2).map({ f() }) }).gist, ((5, 5), (6, 6)).gist, 'an inner map read later';
is @subs.map(-> &f { (1, 2).map(-> $x { (1,).map(-> $y { "$x$y" ~ f() }) }) }).gist,
    '(((115) (215)) ((116) (216)))', 'two levels down';
is @subs.map(-> &f { (1, 2).grep({ f() == 5 }) }).gist, '((1 2) ())', 'an inner grep';
is-deeply (1, { 5 }, 2, { 6 }).map(-> $n, &f { -> { $n * f() } })».().List, (5, 12), 'two parameters';
is-deeply @subs.map(-> &f is copy { my &g = &f; &f = { 9 }; -> { f() + g() } })».().List, (14, 15), 'a copy';
{
    my &f = { 'outer' };
    is-deeply @subs.map(-> &f { -> { f() } })».().List, (5, 6), 'an outer variable of the same name';
}

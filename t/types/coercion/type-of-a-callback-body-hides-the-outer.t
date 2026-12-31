use Test;

plan 11;

# A type that the block of a `.map` or `.grep` declares hides the outer one of
# the name from its declaration to the end of the block, once per element.

my subset S of Int where 1;
is (1..3).map({ my $before = 1 ~~ S; my subset S of Int where 0; $before ~ (1 ~~ S) }).join(' '),
    'TrueFalse TrueFalse TrueFalse', 'a subset in a map';
is (1..3).grep({ my $before = 1 ~~ S; my subset S of Int where 0; $before }).elems, 3, 'in a grep';
ok 1 ~~ S, 'and the outer one after them';

my enum E (a => 1);
is (1..2).map({ my $before = E.enums.keys.join; my enum E (b => 2); $before ~ E.enums.keys }).join(' '),
    'ab ab', 'an enum';

# An ENTER phaser makes the types of its block known ahead of their
# declarations; those of the block stay its own.

my role R { method m { 'outer' } }
{
    ENTER { my $ = 1 }
    my role R { method m { 'inner' } }
    is (5 but R).m, 'inner', 'a role in a block with an ENTER';
}
is (5 but R).m, 'outer', 'and the outer one after it';

my $value = do { ENTER { my $ = 1 }; my role R { method m { 'inner' } }; (5 but R).m };
is $value, 'inner', 'in a do block';
is (5 but R).m, 'outer', 'and after it';

sub f { ENTER { my $ = 1 }; my role R { method m { 'inner' } }; my role R[$p] { method m { "inner $p" } }; (5 but R).m, (5 but R[2]).m }
is f(), ('inner', 'inner 2'), 'two candidates in a sub';
is f(), ('inner', 'inner 2'), 'in a second call';
is (5 but R).m, 'outer', 'and after them';

use Test;

plan 6;

# An operator declared with `is assoc<...>` is installed for a parse-time
# BEGIN that uses it, with its associativity (#20166, ADR-20414): the
# precedence the trait records is no trait of the program's own, so it no
# longer keeps that BEGIN, or any later one, in the BEGIN-time prologue.

my ($top, $nested, $after, $reduce);

sub infix:<cat>($a, $b) is assoc<right> { "($a$b)" }
BEGIN $top = 1 cat 2 cat 3;
is $top, '(1(23))', 'a right-associative operator of the top level';

sub with-op {
    sub infix:<lcat>($a, $b) is assoc<left> { "($a$b)" }
    BEGIN $nested = 1 lcat 2 lcat 3;
}
is $nested, '((12)3)', 'a left-associative operator of a scope';

BEGIN $reduce = [cat] 1, 2, 3;
is $reduce, '(1(23))', 'a reduction over it keeps its associativity';

BEGIN $after = 'ran';
is $after, 'ran', 'a later BEGIN';

is 4 cat 5 cat 6, '(4(56))', 'the operator at run time';
is &infix:<cat>.prec<assoc>, 'right', 'and its precedence';

use v6;
use Test;

# A member of an enum as the end of a sequence that a closure steps, or that
# starts with two members or with a number.

plan 25;

enum E «:A(1) B C D»;
enum S (P => 'p', Q => 'q', R => 'r');
enum N (F => 0.5, G => 1.0, H => 1.5);

# Each slice is one longer than its sequence, which shows that it ends.
sub names(@items) { @items.map({ .defined ?? .gist !! '-' }).join(' ') }

is names((A, *.succ ... C)[^4]), 'A B C -', '*.succ to a member';
is names((D, *.pred ... B)[^4]), 'D C B -', '*.pred to a member';
is names((A, { .succ } ...^ C)[^3]), 'A B -', 'an exclusive end';
is names((A, *.succ ... 3)[^4]), 'A B C -', 'the number of a member as the end';
is names((A, *.succ ... 3, 9)[^5]), 'A B C 9 -', 'more items behind the end';
is names((A, * + 1 ... C)[^4]), 'A 2 3 -', 'a closure that answers numbers';
is names((F, *.succ ... H)[^4]), 'F G H -', 'an enum of Rats';

is names((A, B ... D)[^5]), 'A 2 3 4 -', 'two members step by their numbers';
is (A, C ... *)[^3].map(*.^name), <E Int Int>, '... and only the first stays one';
is names((A, B, C ... D)[^5]), 'A 2 3 4 -', 'three members';
is names((A, B ...^ D)[^4]), 'A 2 3 -', 'two members and an exclusive end';
is names((B, B ... B)[^2]), 'B -', 'the first member is the end';

is names((1 ... C)[^4]), '1 2 3 -', 'from a number up to a member';
is names((5 ... B)[^5]), '5 4 3 2 -', '... and down';
is names((1, 2, 4 ... D)[^4]), '1 2 4 -', '... by a factor';

is names((A ... C)[^4]), 'A B C -', 'one member steps through the enum';
is names((C ... A)[^4]), 'C B A -', '... backwards too';

is names((P, *.succ ... R)[^4]), 'P Q R -', 'an enum of strings';
is names((P, *.succ ... Q)[^3]), 'P Q -', '... that ends early';
is names(('p' ... R)[^4]), 'p q r -', 'from a string to a member';

is names((Less, *.succ ... More)[^4]), 'Less Same More -', 'the members of Order';

# True accepts every item, so the first one is the last.
is names((False, *.succ ... True)[^2]), 'False -', 'False to True with a closure';
is names((0, * + 1 ... True)[^2]), '0 -', 'a number with True as the end';
is names(('a' ... True)[^2]), 'a -', 'a string with True as the end';
is names((True, * + 1 ... 3)[^4]), 'True 2 3 -', 'True as the start';

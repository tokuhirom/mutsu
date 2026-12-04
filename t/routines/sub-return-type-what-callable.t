use Test;

# A `Sub` declared `--> T` has `Callable[T]` mixed in, so its `.WHAT` is the
# composition `Sub+{Callable[T]}`, as on rakudo (#20251). That type object
# agrees with `.^name`. Subs with the same return type share it, and so does
# `Sub but Callable[T]`. It smartmatches `Callable[T]`.

plan 20;

sub g(--> Int) { 1 }
sub h(--> Int) { 2 }
sub s(--> Str) { '' }
sub p() { 1 }
sub c(--> Int:D) { 1 }
sub lit(--> 42) { }
sub none(--> Nil) { }
class Foo { }
sub foo(--> Foo) { Foo }

is &g.WHAT.gist, '(Sub+{Callable[Int]})', '.WHAT of a sub with a return type';
is &g.WHAT.^name, 'Sub+{Callable[Int]}', '.WHAT.^name agrees with .^name';
is &g.^name, 'Sub+{Callable[Int]}', '.^name';
ok &g.WHAT === &h.WHAT, 'two subs with the same return type share the type object';
nok &g.WHAT === &s.WHAT, 'a different return type is a different type object';
ok &g.WHAT === (Sub but Callable[Int]), 'it is the type object Sub but Callable[Int] makes';
ok &g.WHAT === (sub { 1 } but Callable[Int]).WHAT, 'and the .WHAT of a sub with Callable[Int] mixed in';
ok &g.WHAT ~~ Callable[Int], 'the type object smartmatches Callable[Int]';
nok &g.WHAT ~~ Callable[Str], 'but not Callable[Str]';
ok &g.WHAT ~~ Sub, 'and is still a Sub';
is-deeply &g.WHAT.^mro.map(*.^name).List,
    ('Sub+{Callable[Int]}', 'Sub', 'Routine', 'Block', 'Code', 'Any', 'Mu'),
    'its MRO starts at the composition';
is &p.WHAT.gist, '(Sub)', 'a sub without a return type stays a plain Sub';
is &c.WHAT.gist, '(Sub+{Callable[Int:D]})', 'a definite return type keeps its smiley';
ok &c.WHAT ~~ Callable[Int], 'Callable[Int:D] is a Callable[Int]';
is &lit.WHAT.gist, '(Sub+{Callable[Int]})', 'a constant return composes the type of its value';
is &lit.^name, 'Sub+{Callable[Int]}', 'and .^name names that type too';
is &none.WHAT.gist, '(Sub+{Callable[Nil]})', '--> Nil composes Callable[Nil]';
is &foo.WHAT.gist, '(Sub+{Callable[Foo]})', 'a user class return type';
ok (sub { 1 } but Callable[Int]) ~~ Callable[Int], 'a sub with Callable[Int] mixed in smartmatches it';
nok (sub { 1 } but Callable[Int]) ~~ Callable[Str], 'but not Callable[Str]';

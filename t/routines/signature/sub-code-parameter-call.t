use Test;

plan 61;

# A sub that calls the code object in its `&f` parameter, run often enough
# for the specializing tier to take its body.

sub again(&code) { my $last; $last = code() for ^120; $last }

# -- What the callee is

sub apply(&f, $x) { f($x) }
sub none(&f) { f() }
sub two(&f, $x, $y) { f($x, $y) }
sub twice(&f, $x) { f(f($x)) }
sub plus-one($x) { $x + 1 }
my $free = 10;

is again({ apply(-> $v { $v + 1 }, 4) }), 5, 'a pointy block';
is again({ apply({ $_ * 2 }, 4) }), 8, 'a block with $_';
is again({ apply({ $^a ~ '!' }, 'x') }), 'x!', 'a block with a placeholder';
is again({ apply(* + 3, 4) }), 7, 'a WhateverCode';
is again({ apply(&plus-one, 4) }), 5, 'a named sub';
is again({ apply(sub ($v) { $v + $free }, 4) }), 14, 'an anonymous sub with an outer variable';
is again({ apply(&abs, -4) }), 4, 'a built-in routine';
is again({ apply(&infix:<+>.assuming(5), 4) }), 9, 'a primed operator';
is again({ two(&infix:<*>, 4, 5) }), 20, 'an operator';
is again({ none({ 42 }) }), 42, 'no argument';
is again({ none(-> { 'p' }) }), 'p', 'a pointy block without parameters';
is again({ twice(-> $v { $v * 3 }, 2) }), 18, 'a call as the argument of a call';
is again({ two(-> $a, $b { "$a-$b" }, 1, 2) }), '1-2', 'two arguments';
is again({ apply(-> $v, $w = 7 { $v + $w }, 1) }), 8, 'a default of the callee';
is again({ apply(-> *@l { @l.elems }, 1) }), 1, 'a slurpy callee';

multi pick(Int $x) { "int $x" }
multi pick(Str $x) { "str $x" }
is again({ apply(&pick, 3) }), 'int 3', 'a multi, by its first candidate';
is again({ apply(&pick, 'a') }), 'str a', 'and by its second';

class Callable-Thing does Callable { method CALL-ME($x) { "called $x" } }
is again({ apply(Callable-Thing.new, 3) }), 'called 3', 'an object with CALL-ME';

my $calls = 0;
is again({ apply($calls++ %% 2 ?? { "even $_" } !! -> $v { "odd $v" }, 1) }), 'odd 1',
    'callees that change from call to call';

# -- Arguments the callee may write to

sub local-arg(&f) { my $y = 1; f($y); $y }
is again({ local-arg(-> $v is copy { $v = 9 }) }), 1, 'a copy leaves the variable';
is again({ local-arg(-> $v is rw { $v = 9 }) }), 9, 'an `is rw` parameter writes the variable';
is again({ local-arg({ $_ = 8 }) }), 8, 'and so does $_';
is again({ local-arg(sub ($v is raw) { $v = 7 }) }), 7, 'and an `is raw` one';

sub element(&f) { my @a = 1, 2, 3; f(@a[1]); @a.join(',') }
is again({ element(-> $v { $v }) }), '1,2,3', 'an element by value';
is again({ element(-> $v is rw { $v = 9 }) }), '1,9,3', 'an element to write to';

sub param-element(&f, @a) { f(@a[1]) }
my @arr = 4, 5, 6;
is again({ param-element(-> $v { $v }, @arr) }), 5, 'an element of a parameter';
is again({ param-element(-> $v is rw { $v++ }, my @ = 1, 2) }), 2, 'one that is written';

# -- The body around the call

sub sum-of(&f, @l) { my $s = 0; for @l { $s += f($_) }; $s }
is again({ sum-of(* * 2, [1, 2, 3]) }), 12, 'called in a loop over a list';
sub count-to(&f, $n) { my $s = 0; for ^$n -> $i { $s = $s + f($i) }; $s }
is again({ count-to(-> $i { $i * $i }, 4) }), 14, 'called in a loop over a range';
sub guard(&f, $x) { return 'big' if $x > 5; f($x) }
is again({ guard({ "small $_" }, 3) }), 'small 3', 'after a condition';
is again({ guard({ die }, 7) }), 'big', 'not reached';
sub sunk(&f, $x) { f($x); $x + 1 }
my $seen = 0;
is again({ sunk({ $seen++ }, 3) }), 4, 'a call in sink context';
is $seen, 120, 'made once each time';
sub forward(&f, $x) { apply(&f, $x) }
is again({ forward({ $_ + 5 }, 3) }), 8, 'handed on to another sub';
sub forward-last($x, &f) { apply(&f, $x) }
is again({ forward-last(3, { $_ + 6 }) }), 9, 'from the last parameter';
sub spread(&f, @a) { f(|@a) }
is again({ spread(-> $a, $b { $a - $b }, [9, 4]) }), 5, 'with the elements of an array';
sub named-call(&f, $x) { f($x, :k(2)) }
is again({ named-call(-> $v, :$k { $v * $k }, 4) }), 8, 'with a named argument';
sub first-name(&f) { &f.name }
is again({ first-name(&plus-one) }), 'plus-one', 'read as a value';

# -- Leaving the callee

sub finder(@l) { apply({ return "found $_" if $_ == 2 }, 2); 'none' }
is again({ finder([1, 2]) }), 'found 2', '`return` in a block leaves the sub that wrote it';
is again({ (try apply({ die "oops $_" }, 1)) // $!.message }), 'oops 1', 'an exception';
is again({ my $n = 0; for ^5 -> $i { apply({ last if $_ == 3; $n++ }, $i) }; $n }), 3,
    '`last` in the block leaves the loop around it';
is again({ my $n = 0; for ^5 -> $i { apply({ next if $_ == 3; $n++ }, $i) }; $n }), 4,
    'and `next` goes on with it';

# -- Around the sub

sub deep(&f, $n) { $n == 0 ?? f(0) !! deep(&f, $n - 1) }
is again({ deep({ "end $_" }, 20) }), 'end 0', 'recursion with the same callee';
sub caller-name(&f) { f() }
is again({ caller-name({ callframe(1).code.name }) }), 'caller-name', 'the callee sees its caller';
dies-ok { apply(42, 1) }, 'a value that is no code object is refused';
is again({ apply({ $_ }, Nil) }), again({ apply(-> $v { $v }, Nil) }), 'Nil';
my &wrapped = sub ($v) { $v + 1 };
my $before = again({ apply(&wrapped, 1) });
&wrapped.wrap(-> $v { callsame() * 10 });
is again({ apply(&wrapped, 1) }), 20, 'a callee wrapped after the calls became fast';

# -- A code object in a scalar parameter

sub scalar-callee($f, $x) { $f($x) }
is again({ scalar-callee(-> $v { $v + 1 }, 4) }), 5, 'a block in a scalar parameter';
is again({ scalar-callee(&plus-one, 4) }), 5, 'and a named sub';

# -- An element as the argument

sub el(&f, @a) { f(@a[1]) }
sub key(&f, %h) { f(%h<k>) }
sub of-list(&f, $x) { f($x.list[0]) }
class E { has &.f; method m(@a) { &!f(@a[1]) } }
is again({ my @x = 1, 2; el({ $_ = 5 }, @x); @x.join(',') }), '1,5', 'a block that assigns $_ stores the element';
is again({ my @x = 1, 2; el({ $_++ }, @x); @x.join(',') }), '1,3', 'so does one that increments it';
is again({ my @x = 1, 'ab'; el({ s/a/c/ }, @x); @x.join(',') }), '1,cb', 'and a substitution';
is again({ my %h = k => 1; key({ $_ = 5 }, %h); %h<k> }), 5, 'the same for a hash';
is again({ my @x = 1, 2; of-list({ $_ = 5 }, @x); @x.join(',') }), '5,2', 'and for an element of a method call';
is again({ my @x = 1, 2; E.new(f => { $_ = 5 }).m(@x); @x.join(',') }), '1,5', 'and through a code attribute';
is again({ my @x = 1, 2; el({ $_ + 1 }, @x) }), 3, 'a block that reads the element';

# -- Control exceptions that pass through

sub outer-of-two() { sub inner-user() { apply({ return 'from inner' }, 1); 'no' }; inner-user() ~ '!' }
is again({ outer-of-two() }), 'from inner!', '`return` finds the routine around its block, not a later one';
sub recur(&f, $n) { $n ?? recur(&f, $n - 1) !! f($n) }
sub returns-through() { recur({ return 'through' }, 5); 'no' }
is again({ returns-through() }), 'through', '`return` passes several activations of one sub';
sub warned(&f) { my @w; { f(); CONTROL { when CX::Warn { @w.push(.message); .resume } } }; @w.join }
is again({ warned({ apply({ warn "w$_" }, 1) }) }), 'w1', 'a warning resumes in the callee';
is again({ my @got = gather { apply({ take $_ }, 3); apply({ take $_ }, 4) }; @got.join(',') }), '3,4',
    '`take` in the callee';
is again({ my $*DYN = 5; none({ $*DYN }) }), 5, 'a dynamic variable of the caller';

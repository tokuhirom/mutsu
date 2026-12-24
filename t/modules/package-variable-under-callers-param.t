use Test;

# #23543 (GD): a routine writes its package block's own `my` variable, whatever
# a same-named parameter of its caller is bound to.

plan 13;

module G {
    my $lib;
    my Str $typed;
    my $cached;
    my $count;
    my $bound := 42;
    our sub set($v) { $lib = $v; $lib }
    our sub set-three() { $lib = 3; $lib }
    our sub set-typed() { $typed = 'x'; $typed }
    our sub set-typed-wrongly() { $typed = 3 }
    our sub find() {
        $cached //= do {
            my $cached;
            for 1..3 -> $v { if $v == 2 { $cached = "x$v"; last } }
            $cached
        }
    }
    our sub step() { ++$count; $count }
    our sub set-bound() { $bound = 3 }
    our sub own-param(Int $lib) { $lib = 5 }
    our sub own-binding() { do { my $lib := 42; $lib = 5; $lib } }
}

sub by-callable(Callable $lib) { $lib() }
sub by-int(Int $lib) { G::set-three() }
sub by-cached(Callable $cached) { $cached() }
sub by-cached-direct(Int $cached) { G::find() }
sub by-typed(Int $typed) { G::set-typed() }
sub by-typed-wrong(Int $typed) { G::set-typed-wrongly() }
sub by-count(Str $count) { G::step() }
sub by-bound(Int $bound) { G::set-bound() }
sub by-own(Int $lib) { G::own-param(4) }
sub by-own-binding(Int $lib) { G::own-binding() }

is by-callable(&G::set-three), 3, 'called through the parameter itself';
is by-int(4), 3, 'called by name under an Int parameter';
is by-cached(&G::find), 'x2', 'a routine with a block variable of that name, by value';
is by-cached-direct(1), 'x2', 'and by name';
is by-typed(4), 'x', 'a typed package variable keeps its own type';
throws-like { by-typed-wrong(4) }, X::TypeCheck, 'and checks it';
throws-like { G::set-typed-wrongly() }, X::TypeCheck, 'also without the caller';
is by-count('a'), 1, 'an increment';
is by-count('a'), 2, 'which lasts';
dies-ok { by-bound(4) }, 'a package variable bound to a value stays read-only';
dies-ok { by-own(4) }, "the routine's own parameter stays read-only";
dies-ok { by-own-binding(4) }, "the routine's own binding stays read-only";
sub self-write(Int $lib) { $lib = 1 }
dies-ok { self-write(4) }, "the caller's parameter stays read-only";

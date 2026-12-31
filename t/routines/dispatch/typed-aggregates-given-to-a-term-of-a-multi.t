use Test;

# A `\h` beside named arguments, given a typed array or hash, is that container:
# it stores into it, checks what is stored, and an error names the variable.
plan 34;

my proto sub pp(|) {*}
my multi sub pp(\h, $k, :$z) {
    given $k {
        when 'store'   { h[0] = 9 }
        when 'bad'     { h[0] = "x" }
        when 'assign'  { h = 5, 6 }
        when 'badall'  { h = "a", "b" }
        when 'push'    { h.push(7) }
        when 'of'      { h.of }
        when 'closure' { my $c = { h[1] = 8 }; $c() }
        when 'closbad' { my $c = { h[0] = "x" }; $c() }
        when 'relay'   { inner(h) }
        when 'again'   { pp(h, 'store', :z) }
        when 'against' { pp(h, 'bad', :z) }
        when 'plain'   { no-named(h) }
        when 'typed'   { typed(h) }
        when 'alias'   { my @c := h; @c[0] = 4 }
    }
}
my multi sub pp(array[int] \a, Str:D $k, :$z) {
    given $k {
        when 'store' { a[0] = 9 }
        when 'push'  { a.push(7) }
    }
}
sub inner(\v)         { v[0] = "x" }
sub no-named(\v)      { v[0] = 3 }
sub typed(Int @v)     { @v.elems }
sub message(&code)    { try code(); $! ?? $!.message !! 'lived' }

# Several rounds: the later ones take the remembered way.
for ^3 {
    my Int @a = 1, 2;
    pp(@a, 'store', :z);
    pp(@a, 'closure', :z);
    is-deeply @a, (my Int @ = 9, 8), 'stores reach the typed array' if $_ == 2;
    pp(@a, 'assign', :z);
    pp(@a, 'push', :z);
    is-deeply @a, (my Int @ = 5, 6, 7), 'so do an assignment and a push' if $_ == 2;
    pp(@a, 'again', :z);
    is @a[0], 9, 'and one through a second multi' if $_ == 2;
    pp(@a, 'plain', :z);
    is @a[0], 3, 'and one through a plain sub' if $_ == 2;
    pp(@a, 'alias', :z);
    is @a[0], 4, 'and one through a bound array' if $_ == 2;
    is pp(@a, 'typed', :z), 3, 'the term still is an Int array' if $_ == 2;
    is-deeply pp(@a, 'of', :z), Int, 'its element type' if $_ == 2;
    for <bad closbad against relay> -> $k {
        like message({ pp(@a, $k, :z) }), /'element of @a; expected Int but got Str'/,
            "$k names the caller's variable" if $_ == 2;
        dies-ok { pp(@a, $k, :z) }, "$k dies in round $_" if $_ < 2 && $k eq 'bad';
    }
    dies-ok { pp(@a, 'badall', :z) }, 'a list of the wrong type is refused' if $_ == 2;
    is @a[0], 4, 'nothing was stored' if $_ == 2;
}

class Holder {
    has Int @.a = 1, 2;
    has Int %.h = a => 1;
    method go($k)  { pp(@!a, $k, :z) }
    method hgo($k) { hh(%!h, $k, :z) }
}
my proto sub hh(|) {*}
my multi sub hh(\h, $k, :$z) {
    given $k {
        when 'store' { h<b> = 2 }
        when 'bad'   { h<a> = "x" }
        when 'incr'  { h<c>++ }
        when 'of'    { h.keyof }
    }
}
my multi sub hh(array[int] \a, Str:D $k, :$z) { }

for ^3 {
    my $o = Holder.new;
    $o.go('store');
    $o.go('push');
    is-deeply $o.a.List, (9, 2, 7), 'an attribute array' if $_ == 2;
    like message({ $o.go('bad') }), /'element of @!a;'/, 'its error names it' if $_ == 2;
    $o.hgo('store');
    $o.hgo('incr');
    is-deeply $o.h.sort.List, (a => 1, b => 2, c => 1), 'an attribute hash' if $_ == 2;
    like message({ $o.hgo('bad') }), /'expected Int but got Str'/, 'which checks too' if $_ == 2;
}
{
    my Int %h{Rat} = 1.5 => 1;
    is-deeply hh(%h, 'of', :z), Rat, 'a hash with a key type' for ^2;
    my %p = a => 1;
    hh(%p, 'bad', :z);
    is %p<a>, 'x', 'an untyped hash takes anything';
    my int @n = 1, 2;
    pp(@n, 'store', :z) for ^2;
    is @n[0], 9, 'a native array';
    my Int @s[3] = 1, 2, 3;
    pp(@s, 'store', :z) for ^2;
    is @s[0], 9, 'a shaped array';
    my Str @t = <p q>;
    like message({ pp(@t, 'store', :z) }), /'element of @t; expected Str but got Int'/,
        'another array names itself';
}
# Two arrays in turn at one site: the name is of this call's.
{
    my Int @first = 1; my Int @second = 1;
    my @m;
    @m.push(message({ pp(@first, 'bad', :z) }), message({ pp(@second, 'bad', :z) })) for ^2;
    like @m[2], /'@first'/, 'the first by its name';
    like @m[3], /'@second'/, 'the second by its';
    ok @m[0] eq @m[2] && @m[1] eq @m[3], 'each round the same';
}
# A whole assignment leaves the variable's container as it was for the next
# call, also where a cell holds it.
{
    state Int @a = 1, 2;
    sub empty(\h, :$n) { h[0] = 5; h = (); 1 }
    empty(@a, :n) for ^2;
    is-deeply @a, Array[Int].new, 'emptied twice';

    my int @i = 1, 2;
    sub refill(\h, :$n) { my \z = h; z = 4, 5; 1 }
    my &block = { refill(@i, :n) };
    block() for ^2;
    is-deeply @i, array[int].new(4, 5), 'a native array stays native';

    my %h{Int} = 1 => 2;
    sub keyed(\h, :$n) { h{3} = 1; my \z = h; z = 4, 5; 1 }
    sub relay(%h) { keyed(%h, :n) }
    relay(%h) for ^2;
    is-deeply %h.keys.List, (4,), 'a hash is emptied first';
    is %h{4}, 5, 'and filled';
}
# The refusal names the variable an alias stands for.
{
    my Int @b = 1, 2;
    my @a := @b;
    sub bad(\h, :$n) { h = "x", 1; 1 }
    for ^2 {
        try bad(@a, :n);
        like $!.message, /'@b'/, 'an alias goes by the name of its array';
    }
}

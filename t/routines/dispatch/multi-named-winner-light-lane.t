# A multi call that passes a named argument, and a winner whose named parameter
# is omitted, reuse the winner the same argument types picked before. Every
# block here calls the same site many times, mixing shapes that must not share
# a winner or a bind.
use Test;

plan 28;

multi a(Int $x, Int :$k!) { "int/int $x $k" }
multi a(Int $x, Str :$k!) { "int/str $x $k" }
multi a(Str $x, Int :$k!) { "str/int $x $k" }
multi a(Int $x, :$z!)     { "z $x $z" }

{
    my @got;
    for ^30 -> $i {
        for 1, 'v' -> $v { @got.push: a($i, k => $v) }
        @got.push: a("s$i", k => $i);
        @got.push: a($i, z => $i);
    }
    is @got[0..3].join('|'), 'int/int 0 1|int/str 0 v|str/int s0 0|z 0 0', 'first round';
    is @got[116..119].join('|'), 'int/int 29 1|int/str 29 v|str/int s29 29|z 29 29', 'last round';
}

# The name is part of what picks the winner, and so is its absence.
multi b(Int $x, :$k) { "k:{$k // 'none'}" }
multi b(Str $x, :$k) { "str k:{$k // 'none'}" }
{
    my @got;
    for ^20 -> $i {
        @got.push: b($i);
        @got.push: b($i, k => $i);
        @got.push: b($i, :k);
        @got.push: b("s");
    }
    is @got.tail(4).join('|'), 'k:none|k:19|k:True|str k:none', 'omitted, passed, flag, other type';
    is @got.head(4).join('|'), 'k:none|k:0|k:True|str k:none', 'the same on the first round';
}

# An unknown named argument still fails, after the known one is remembered.
{
    for ^10 { b(1, k => 2) }
    dies-ok { b(1, nope => 2) }, 'an unknown named argument is refused';
    dies-ok { a(1, k => 1.5) }, 'a value no candidate takes is refused';
    is a(1, k => 2), 'int/int 1 2', 'and the family still answers';
}

# Defaults are evaluated for the call that omits the argument.
my $n = 0;
multi c(Int $x, Int :$k = 7) { $x + $k }
multi c(Str $x, Int :$k = 9) { "$x$k" }
is (^10).map({ c($_) }).sum, 115, 'constant default';
is (^10).map({ c($_, k => 1) }).sum, 55, 'default overridden';
is c('q'), 'q9', 'the other candidate keeps its own default';

# A container passed by name is shared, not copied.
multi d(Int $x, :$list!) { $list.push($x); $list.elems }
multi d(Str $x, :$list!) { 'str' }
{
    my @l;
    d($_, list => @l) for ^5;
    is @l.join(','), '0,1,2,3,4', 'an array passed by name to a scalar parameter is shared';
    my %h;
    multi e(Int $x, :%into!) { %into{$x} = 1 }
    multi e(Str $x, :%into!) { 'str' }
    e($_, into => %h) for ^5;
    is %h.elems, 5, 'a hash passed by name is shared';
}

# A typed container keeps its constraint, and an assignment through the
# parameter reaches the caller's container.
multi tc(Int $x, :$list!) { $list.push($x) }
multi tc(Str $x, :$list!) { $list = 1 }
{
    my Int @t;
    tc($_, list => @t) for ^4;
    is @t.join(','), '0,1,2,3', 'a typed array passed by name is shared';
    multi bad(Int $x, :$list!) { $list.push('s') }
    multi bad(Str $x, :$list!) { 0 }
    my $died = 0;
    for ^3 { bad(1, list => @t); CATCH { default { $died++ } } }
    is $died, 3, 'and keeps its element type';
    my %h = a => 1;
    multi put(Int $x, :$map!) { $map{$x} = $x }
    multi put(Str $x, :$map!) { 0 }
    put($_, map => %h) for ^3;
    is %h.keys.sort.join(','), '0,1,2,a', 'an untyped hash is shared';
    my @u = 1, 2;
    multi set(Int $x, :$list!) { $list[0] = $x }
    multi set(Str $x, :$list!) { 0 }
    set($_, list => @u) for ^6;
    is @u.join(','), '5,2', 'an element assignment reaches the caller';
}

# `is copy` and a readonly parameter.
multi f(Int $x, :$k! is copy) { $k++; $k }
multi f(Str $x, :$k!) { $k }
{
    my $v = 5;
    my @got = (^6).map: { f(1, k => $v) };
    is @got.join(','), '6,6,6,6,6,6', 'is copy starts from the argument each time';
    is $v, 5, 'and leaves the variable alone';
}
multi ro(Int $x, :$k!) { $k = 1 }
multi ro(Str $x, :$k!) { $k }
{
    my $v = 5;
    ro('a', k => $v) for ^5;
    my $died = 0;
    for ^4 { ro(1, k => $v); CATCH { default { $died++ } } }
    is $died, 4, 'a named parameter is read-only';
    is $v, 5, 'the variable is unchanged';
}

# nextsame and samewith reach the family from a remembered winner.
multi g(Int $x, :$k!) { 'Int>' ~ callsame() }
multi g(Any $x, :$k!) { "Any$k" }
multi h(Int $x, :$k!) { 'h' ~ samewith("$x", :$k) }
multi h(Str $x, :$k!) { "$x$k" }
{
    my @got = (^8).map: { g($_, k => $_) };
    is @got.tail, 'Int>Any7', 'callsame from a remembered winner';
    @got = (^8).map: { h($_, k => $_) };
    is @got.tail, 'h77', 'samewith from a remembered winner';
}

# A `where` on a named parameter runs for every call.
multi w(Int $x, :$k! where * > 3) { "big" }
multi w(Int $x, :$k!) { "small" }
is (^8).map({ w(1, k => $_) }).join(','), 'small,small,small,small,big,big,big,big',
    'a where on a named parameter picks per value';

# A proto in front, and an inner family of the same name.
proto p(|) {*}
multi p(Int $x, :$k!) { "outer $k" }
multi p(Str $x, :$k!) { "outer str $k" }
sub site($k) { p(1, :$k) }
is (^5).map({ site($_) }).tail, 'outer 4', 'through a proto';
{
    proto p(|) {*}
    multi p(Int $x, :$k!) { "inner $k" }
    is (^5).map({ p(1, k => $_) }).tail, 'inner 4', 'an inner proto shadows it';
}
is (^5).map({ p(1, k => $_) }).tail, 'outer 4', 'and the outer one is back';

# A wrap added between two calls of a warm site is honoured.
multi q(Int $x, :$k!) { "q$k" }
multi q(Str $x, :$k!) { 'str' }
sub qsite { q(1, k => 2) }
qsite() for ^5;
my $handle = &q.wrap(-> |c { '[' ~ callsame() ~ ']' });
is qsite(), '[q2]', 'the family wrapped after the site is warm';
&q.unwrap($handle);
is qsite(), 'q2', 'and unwrapped again';

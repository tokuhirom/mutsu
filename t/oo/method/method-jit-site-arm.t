use Test;

# ADR-19537 S2/S3: a method-call site in JIT code whose site cache answered
# with a kernel plan calls the kernel straight from native code, guarded by
# the receiver's class and the registry generations. Each change below
# happens after the loop body has been compiled (well past the JIT
# threshold), so the arm must notice it and take the generic path.

plan 11;

class Shape {
    has $.w;
    has $.h;
    method area() { $!w * $!h }
    method label() { "shape " ~ $.w ~ "x" ~ $.h }
}
class Square is Shape { method area() { $.w * $.w } }
class Tri    is Shape { method area() { $.w * $.h * 0.5e0 } }
class Wide   is Shape { method label() { "wide " ~ $.w } }
class Tall   is Shape { method label() { "tall " ~ $.h } }
class Big    is Shape { method label() { "big" } }

# A hot monomorphic site.
sub areas(@s) { my $t = 0; $t += .area for @s; $t }
my @one = Shape.new(w => 2, h => 3) xx 300;
is areas(@one), 1800, 'a hot monomorphic site';
is areas(@one), 1800, 'and again with the compiled arm';

# The same site, polymorphic: each class gets its own answer.
my @poly = flat (Shape.new(w => 2, h => 3), Square.new(w => 2, h => 9),
                 Tri.new(w => 2, h => 4)) xx 200;
is areas(@poly), (6 + 4 + 4e0) * 200, 'a polymorphic site, three classes';

# More classes than an arm holds: the extra ones take the generic path.
sub labels(@s) { my @r; @r.push: .label for @s; @r }
my @mega = flat (Shape.new(w => 1, h => 2), Wide.new(w => 3, h => 0),
                 Tall.new(w => 0, h => 4), Big.new(w => 0, h => 0),
                 Square.new(w => 5, h => 5)) xx 60;
is labels(@mega)[^5].join('|'), 'shape 1x2|wide 3|tall 4|big|shape 5x5',
    'a megamorphic site answers every class';

# A runtime mixin on one receiver after the site is compiled.
{
    my @s = Shape.new(w => 1, h => 1) xx 300;
    labels(@s) for ^2;
    role Loud { method label() { "LOUD" } }
    @s[5] does Loud;
    my @r = labels(@s);
    is @r[5], 'LOUD', 'a mixed-in receiver takes its own method';
    is @r[4], 'shape 1x1', 'and its neighbours keep the arm';
}

# augment after the site is compiled: the registry generation moves.
{
    use MONKEY-TYPING;
    class Box { has $.n; method tag() { "box " ~ $.n } }
    class BigBox is Box { }
    sub tags(@b) { my @r; @r.push: .tag for @b; @r }
    my @b = BigBox.new(n => 7) xx 300;
    tags(@b) for ^2;
    augment class BigBox { method tag() { "bigbox " ~ $.n } }
    is tags(@b)[0], 'bigbox 7', 'augment is seen by a compiled site';
}

# A wrap after the site is compiled (docs/rakudo-divergences.md C2).
{
    class Cup { has $.v; method fill() { "cup " ~ $.v } }
    sub fills(@c) { my @r; @r.push: .fill for @c; @r }
    my @c = Cup.new(v => "tea") xx 300;
    fills(@c) for ^2;
    Cup.^find_method('fill').wrap(sub ($self) { "wrapped " ~ callsame() });
    is fills(@c)[0], 'wrapped cup tea', 'a wrap is seen by a compiled site';
}

# A value the kernel refuses falls back to the generic call.
{
    my @s = flat Shape.new(w => 2, h => 3) xx 299, Shape.new(w => 2.5, h => 2);
    is areas(@s), 299 * 6 + 5.0, 'a Rat attribute takes the generic path';
}

# Concurrent calls through one compiled site.
{
    my @t = await (^4).map: -> $i {
        start { areas(Shape.new(w => $i, h => 2) xx 300) }
    };
    is-deeply @t, [0, 600, 1200, 1800], 'concurrent calls through a compiled site';
}

# The answer does not depend on whether arms are built.
{
    my $script = q:to/END/;
        class P { has $.x; method d() { $!x * 2 }; method s() { "p" ~ $.x } }
        my $t = 0; my $u = '';
        for ^500 { my $p = P.new(x => $_); $t += $p.d; $u = $p.s }
        print "$t $u";
        END
    my $on  = run($*EXECUTABLE, '-e', $script, :out).out.slurp(:close);
    my $off = run($*EXECUTABLE, '-e', $script, :out,
                  :env(%*ENV, MUTSU_JIT_SPEC => 'off')).out.slurp(:close);
    is $on, $off, 'MUTSU_JIT_SPEC=off gives the same answer';
}

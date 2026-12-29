use Test;
use MONKEY-SEE-NO-EVAL;

# An iterable object read from a variable is one item.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 9;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "211\n1\n2\n3\n1\n3\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; sub f { my $x = It.new }; say set(f(),f()).elems, bag(f()).elems, set(f()).elems; my @a = f(); say @a.elems; say (f(),1).flat.elems; my @b = It.new; say @b.elems; say [f()].elems; say [It.new].elems
    CODE

shows Q:to/CODE/, "211\n1\n2\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; sub f { my $x = It.new; $x }; say set(f(),f()).elems, bag(f()).elems, set(f()).elems; my @a = f(); say @a.elems; say (f(),1).flat.elems
    CODE

shows Q:to/CODE/, "21\n21\n1221\n";
    my class It does Iterable { method iterator { (1,2,3).iterator }; method !s(\i) is raw { my $x = self }; method t(\a, :$I) { $I ?? self!s(a.iterator) !! X::Assignment::RO.new(value => self).throw } }; sub f { It.new.t((1,2), :I) }; say set(f(),f()).elems, bag(f()).elems; multi sub g(+@a) { It.new.t(@a, :I) }; say set(g(),g()).elems, bag(g()).elems; for f() { print 1 }; for g() { print 2 }; proto sub h(|) is nodal {*}; multi sub h(+@a) { It.new.t(@a, :I) }; say set(h(1),h(1)).elems, bag(h(2)).elems
    CODE

shows Q:to/CODE/, "2\n1\n";
    my class It is IterationBuffer does Iterable { method new { self.CREATE!s }; method iterator { (1,2,3).iterator }; method !s is raw { my $x = self } }; say set(It.new, It.new).elems; my @a = It.new; say @a.elems
    CODE

shows Q:to/CODE/, "2\n1\n2\n";
    my class It is List { method t() { my $x = self } }; sub f { It.new(1,2,3).t }; say set(f(),f()).elems; my @a = f(); say @a.elems; say set(It.new(1,2)).elems
    CODE

shows Q:to/CODE/, "3\n1\n1\n1\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; my class H { has $.i = It.new; method j { $!i }; method k is rw { $!i }; method l { return $!i } }; my @a = H.new.i; say @a.elems; @a = H.new.j; say @a.elems; @a = H.new.k; say @a.elems; @a = H.new.l; say @a.elems
    CODE

shows Q:to/CODE/, "1\n3\n1\n3\n3\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; sub f($x) { $x }; my @a = f(It.new); say @a.elems; sub g(\x) { x }; @a = g(It.new); say @a.elems; sub h($x) { return $x }; @a = h(It.new); say @a.elems; sub i { my $x := It.new; $x }; @a = i(); say @a.elems; sub j { It.new }; @a = j; say @a.elems
    CODE

shows Q:to/CODE/, "1\n1\n1\n1\n1\n1\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; my &f = { my $x = It.new; $x }; my @a = f(); say @a.elems; @a = do { my $x = It.new; $x }; say @a.elems; my $y = It.new; @a = (1 ?? $y !! 2); say @a.elems; @a = $y || 3; say @a.elems; @a = ($y); say @a.elems; @a = $y // 3; say @a.elems
    CODE

shows Q:to/CODE/, "1\n1\n1\n3\n1\n";
    my class It does Iterable { method iterator { (1,2,3).iterator } }; my %h = a => It.new; my @a = %h<a>; say @a.elems; my @l = It.new,; say @l.elems; @a = @l[0]; say @a.elems; @a = (It.new, 1)[0]; say @a.elems; @a = %h.values; say @a.elems
    CODE

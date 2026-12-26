use Test;

# `cond and @!a = LIST`: the assignment as an expression fills the attribute's
# own Array, as the statement does (#23855).

plan 18;

my class C {
    has @!a;
    has Int @!typed;
    has @.pub;
    method set($c, *@v) { $c and @!a = @v; self }
    method set-value(*@v) { (@!a = @v).elems }
    method set-one($v) { my $r = (@!a = $v); $r }
    method clear() { @!a.elems and @!a = (); self }
    method set-typed($c, *@v) { $c and @!typed = @v; @!typed.elems }
    method set-pub($c, *@v) { $c and @!pub = @v; self }
    method get() { @!a }
    method str() { @!a.join(',') }
    method self-assign() { True and @!a = @!a; self }
    method grow() { (True and @!a = 7, 8).push(9); self }
}

my $o = C.new;
is $o.set(True, 1, 2).str, '1,2', 'the first store';
is $o.set(True, 3, 4, 5).str, '3,4,5', 'the second store of the site';
is $o.set(False, 9).str, '3,4,5', 'a false condition stores nothing';
my @held := $o.get;
$o.set(True, 6);
is @held.join(','), '6', 'a holder of the Array sees the store';
is $o.set-value(1, 2, 3), 3, 'the value is the Array';
is $o.set-value(1), 1, 'again';
$o.set-one([1, 2]);
is $o.get.elems, 1, 'an itemized list is one element';
$o.set-one([1, 2]) for ^3;
is $o.get.elems, 1, 'also on later stores';
is $o.clear.str, '', 'cleared';
is $o.clear.str, '', 'and left alone';
is $o.set(True, 1, 2).self-assign.str, '1,2', 'assigned to itself';
is $o.self-assign.str, '1,2', 'twice';
is $o.grow.str, '7,8,9', 'the value is the attribute itself';
is $o.grow.str, '7,8,9', 'the second time too';
is C.new.set(True, 5).str, '5', 'another object has its own Array';
is $o.str, '7,8,9', 'the first one keeps its elements';
is $o.set-typed(True, 1, 2), 2, 'a typed attribute';
dies-ok { $o.set-typed(True, 'x') }, 'checks its elements';

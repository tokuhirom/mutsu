use Test;

# An attribute with a declared shape takes an assignment into that shape,
# whoever assigns; and a shaped array is filled from one list held in a `$`.
# The expected values are rakudo's.

plan 23;

class Shaped {
    has @.a[2] is rw;
}

is-deeply Shaped.new(a => 3).a.raku, 'Array.new(:shape(2,), [3, Any])', '.new';
is-deeply Shaped.bless(a => 3).a.raku, 'Array.new(:shape(2,), [3, Any])', '.bless';
is-deeply Shaped.new.clone(a => 7).a.raku, 'Array.new(:shape(2,), [7, Any])', '.clone';
is-deeply Shaped.new(a => 3).clone(a => (1, 2)).a.raku, 'Array.new(:shape(2,), [1, 2])',
    '.clone with a list';
throws-like { Shaped.new.clone(a => (1, 2, 3)) }, Exception, message => /'out of range'/,
    '.clone with too many elements';
throws-like { Shaped.new(a => (1, 2, 3)) }, Exception, message => /'out of range'/,
    '.new with too many elements';

class Assigned {
    has @.a[2];
    submethod BUILD(:$z) { @!a = $z }
    method store($z) { @!a = $z }
}
is-deeply Assigned.new(z => 3).a.raku, 'Array.new(:shape(2,), [3, Any])', 'BUILD assigns a number';
is-deeply Assigned.new(z => (1, 2)).a.raku, 'Array.new(:shape(2,), [1, 2])', 'BUILD assigns a list';
given Assigned.new(z => 3) {
    .store([4, 5]);
    is-deeply .a.raku, 'Array.new(:shape(2,), [4, 5])', 'a method assigns an array';
}

class Attributive {
    has @.a[2];
    submethod BUILD(:@!a) { }
}
is-deeply Attributive.new.a.raku, 'Array.new(:shape(2,), [Any, Any])', ':@!a, not given';
is-deeply Attributive.bless.a.raku, 'Array.new(:shape(2,), [Any, Any])', ':@!a, not given to bless';
is-deeply Attributive.new(a => (3, 4)).a.raku, 'Array.new(:shape(2,), [3, 4])', ':@!a, given';

class Typed {
    has Int @.a[2];
}
is-deeply Typed.new(a => 7).a.raku, 'Array[Int].new(:shape(2,), [7, Int])', 'typed: .new';
is-deeply Typed.new.clone(a => 5).a.raku, 'Array[Int].new(:shape(2,), [5, Int])', 'typed: .clone';
dies-ok { Typed.new.clone(a => "x") }, 'typed: .clone checks';

my $list = (1, 2);
is-deeply Shaped.new(a => $list).a.raku, 'Array.new(:shape(2,), [1, 2])', 'a list in a `$` to .new';
{
    my $o = Shaped.new;
    $o.a = $list;
    is-deeply $o.a.raku, 'Array.new(:shape(2,), [1, 2])', 'a list in a `$` to the accessor';
}

my @v[2] = $list;
is-deeply @v.raku, 'Array.new(:shape(2,), [1, 2])', 'a list in a `$` initializes a variable';
my $range = 3 .. 4;
@v = $range;
is-deeply @v.raku, 'Array.new(:shape(2,), [3, 4])', 'a range in a `$`';
my $seq = (5, 6).Seq;
@v = $seq;
is-deeply @v.raku, 'Array.new(:shape(2,), [5, 6])', 'a Seq in a `$`';
@v = $list, 7;
is-deeply @v.raku, 'Array.new(:shape(2,), [(1, 2), 7])', 'an item of a longer list stays one element';
my @m[2;2];
my $rows = [[1, 2], [3, 4]];
@m = $rows;
is-deeply @m.raku, 'Array.new(:shape(2, 2), [1, 2], [3, 4])', 'rows in a `$`';
my int @n[2];
@n = $list;
is-deeply @n.raku, 'array[int].new(:shape(2,), [1, 2])', 'a native array';

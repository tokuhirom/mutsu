use Test;

# A `*%o` holds each named argument as the caller passed it: a bare value has
# no container, a variable's or a hash element's container is the caller's own
# (#23284, #23285). The expected values are rakudo's.

plan 54;

sub runs(*%o) { my $c = 0; for %o<l> { $c++ }; $c }
sub adverb-runs(*%o) { my $c = 0; for %o<l>:v { $c++ }; $c }
sub elems(*%o) { my @x = %o<l>; @x.elems }
sub set(*%o) { %o<x> = 7; %o<x> }
sub forward(*%o) { set(|%o) }
class K {
    method runs(*%o) { my $c = 0; for %o<l> { $c++ }; $c }
    method implicit { my $c = 0; for %_<l> { $c++ }; $c }
    method set(*%o) { %o<x> = 7 }
    method set-implicit { %_<x> = 7 }
}

my @l = 1, 2, 3;
my $s = [1, 2, 3];
is runs(l => [1, 2]), 2, 'an array literal is iterated';
is runs(l => (1, 2)), 2, 'a list literal is iterated';
is runs(l => @l), 3, 'an array variable is iterated';
is runs(:@l), 3, ':@l is iterated';
is runs(l => {a => 1, b => 2}), 2, 'a hash is iterated';
is runs(l => 1..4), 4, 'a range is iterated';
is runs(l => $s), 1, 'a scalar holding an array is one item';
is runs(l => $[1, 2]), 1, 'an itemized array is one item';
is adverb-runs(l => [1, 2]), 2, 'the same with :v';
is elems(l => @l), 3, 'assigning the entry to an array spreads it';
is K.runs(l => [1, 2]), 2, 'a method: literal';
is K.runs(:@l), 3, 'a method: variable';
is K.runs(l => $s), 1, 'a method: scalar';
is K.implicit(l => [1, 2]), 2, 'the implicit %_ of a method';
is (-> *%o { my $c = 0; for %o<l> { $c++ }; $c })(l => @l), 3, 'a block';

{
    my %h = l => [1, 2];
    is runs(|%h), 1, 'an element of a slipped hash is one item';
}

# --- |%h passes the elements themselves ---
{
    my %h = x => 1;
    set(|%h);
    is %h<x>, 7, 'a store through *%o reaches the slipped hash';
}
{
    my $h = {x => 1};
    set(|$h);
    is $h<x>, 7, '... a hash in a scalar';
}
{
    my %h = x => 1;
    my %g = x => 2;
    set(|%h, |%g);
    is-deeply (%h<x>, %g<x>), (1, 7), '... the last of two hashes with the key';
}
{
    my %h = x => 1;
    my $y = 3;
    set(|%h, x => $y);
    is-deeply (%h<x>, $y), (1, 7), '... a later named argument wins';
}
{
    my %h = x => 1;
    forward(|%h);
    is %h<x>, 7, '... through a routine that slips its own *%o';
}
{
    my Int %h = x => 1;
    sub bad(*%o) { %o<x> = 'a' }
    throws-like { bad(|%h) }, X::TypeCheck::Assignment, 'the element keeps its type';
    is %h<x>, 1, '... and its value';
}
{
    my %h = x => 1;
    K.set(|%h);
    is %h<x>, 7, 'a method with *%o';
    %h = x => 1;
    K.new.set(|%h);
    is %h<x>, 7, '... on an instance';
    %h = x => 1;
    K.set-implicit(|%h);
    is %h<x>, 7, "... through the implicit %_";
}
{
    my %h = x => 1;
    sub rw(:$x! is rw) { $x = 2 }
    rw(|%h);
    is %h<x>, 2, 'a named is rw parameter';
    sub raw(:$x is raw) { $x = 3 }
    raw(|%h);
    is %h<x>, 3, 'a named is raw parameter';
    sub plain(:$x) { $x }
    is plain(|%h), 3, 'a plain named parameter reads the value';
    my $code = -> *%o { %o<x> = 4 };
    $code(|%h);
    is %h<x>, 4, 'a block';
    multi m(*%o) { %o<x> = 5 }
    m(|%h);
    is %h<x>, 5, 'a multi';
}
{
    my %h = x => 1;
    sub copy(*%o is copy) { %o<x> = 9 }
    copy(|%h);
    is %h<x>, 1, '*%o is copy leaves the hash alone';
    my $x = 1;
    copy(:$x);
    is $x, 1, '... and a variable';
    sub replace(*%o) { %o<x>:delete; %o<n> = 1 }
    replace(|%h);
    is-deeply %h, (my % = x => 1), 'deleting and adding entries stays in %o';
}

# --- loops over the entries write there too ---
{
    my $x = 1;
    sub values(*%o) { for %o.values { $_ = 2 } }
    values(:$x);
    is $x, 2, 'for %o.values';
    sub kv(*%o) { for %o.kv -> $k, $v is rw { $v = 3 } }
    kv(:$x);
    is $x, 3, 'for %o.kv with is rw';
    sub pairs(*%o) { for %o.pairs { .value = 4 } }
    pairs(:$x);
    is $x, 4, 'for %o.pairs';
    my %h = a => 1, b => 2;
    sub bump(*%o) { $_++ for %o.values }
    bump(|%h);
    is-deeply %h, (my % = a => 2, b => 3), '... and out of a slipped hash';
    dies-ok { values(x => 3) }, 'a bare value refuses the store';
}

# --- a bare value has no container to store into ---
{
    sub store(*%o) { %o<l> = 5 }
    dies-ok { store(l => [1, 2]) }, 'an array literal';
    dies-ok { store(l => (1, 2)) }, 'a list literal';
    dies-ok { store(l => @l) }, 'an array variable';
    is-deeply @l, [1, 2, 3], '... is left alone';
    sub add(*%o) { %o<l>.push(4) }
    add(:@l);
    is-deeply @l, [1, 2, 3, 4], 'but .push reaches it';
}

# --- an argument read from a readonly parameter or loop variable is bare ---
{
    sub from-param($p) { set(x => $p) }
    dies-ok { from-param(1) }, 'a readonly parameter';
    dies-ok { for 1..2 -> $i { set(x => $i) } }, 'a loop variable over values';
    sub from-copy($p is copy) { set(x => $p); $p }
    is from-copy(1), 7, 'an is copy parameter is a container';
    dies-ok { for 1..2 { set(x => $_) } }, 'the topic of a loop over values';
    my @a = 1, 2;
    for @a { set(x => $_) }
    is-deeply @a, [7, 7], '... and of a loop over containers';
    constant K = 4;
    dies-ok { set(x => K) }, 'a constant';
    my $v := 5;
    dies-ok { set(x => $v) }, 'a variable bound to a value';
    sub from-raw(\p) { set(x => p) }
    dies-ok { from-raw(1) }, 'a sigilless parameter given a value';
    my $z = 1;
    from-raw($z);
    is $z, 7, '... and given a variable';
    class Setter { method set(*%o) { %o<x> = 7 } }
    dies-ok { for 1..2 { Setter.set(x => $_) } }, 'the topic, to a method';
}

use Test;

# A `for` loop over plain values binds its topic to the value itself: an
# `is rw` parameter refuses it with X::Parameter::RW, however the call reads
# `$_` (#20827). A writable topic still binds.

plan 9;

sub r($s is rw) { $s = "R" }

sub call(&c) { c() }
for (1, 2) {
    try call({ r($_) });
    is $!.^name, 'X::Parameter::RW', 'r($_) in a closure another routine calls';
}

my @names;
for (1, 2) { try r($_); @names.push($!.^name) }
is-deeply @names, ['X::Parameter::RW', 'X::Parameter::RW'], 'try r($_) as a statement';

@names = ();
for (1, 2) { try .&r; @names.push($!.^name) }
is-deeply @names, ['X::Parameter::RW', 'X::Parameter::RW'], '.&r';

@names = ();
for 1..2 { try r($_); @names.push($!.^name) }
is-deeply @names, ['X::Parameter::RW', 'X::Parameter::RW'], 'a range topic';

my @a = 1, 2;
for @a { r($_) }
is-deeply @a, ['R', 'R'], 'an array topic is a writable container';

my %h = a => 1;
for %h.values { r($_) }
is %h<a>, 'R', 'hash values are writable containers';

my @v;
for (1, 2) { my $v = $_; r($v); @v.push($v) }
is-deeply @v, ['R', 'R'], 'a copy into a variable is writable';

sub rr($s is raw) { $s }
is-deeply (1, 2).map({ rr($_) }).List, (1, 2), 'is raw still binds the value';

use Test;

plan 50;

# A slurpy filled only with values that are in no container holds those bare
# values, whichever slurpy it is and however the call is spelled.
sub kind(*@x) { @x[0].VAR.^name }
my $v = 5;
my @a = 1, 2;
is kind(1 ?? 2 !! 3), 'Int', 'a ternary of literals';
is kind(1 && 2), 'Int', '&& of literals';
is kind('a'.chars), 'Int', 'a method that answers a new value';
is kind($v.Str), 'Str', 'the same on a variable';
is kind($v++), 'Int', '++';
is kind(|(1, 2)), 'Int', 'a slipped list of literals';
is kind(Any), 'Any', 'the type object Any';

is kind($v), 'Scalar', 'a variable has a container';
is kind(1 ?? $v !! 3), 'Scalar', 'so has a ternary that may answer one';
is kind(@a.head), 'Scalar', 'and an element of an array';
is kind(|($v, 2)), 'Scalar', 'and a slipped list with a variable';
is kind(|@a), 'Scalar', 'and a slipped array';

my constant IMMUTABLE = 'Cannot assign to an immutable value';
sub refuses(&code, Str $what) {
    throws-like &code, X::AdHoc, $what, message => IMMUTABLE;
}

sub store(*%h) { %h<a> = 2; %h<a> }
refuses { store(a => 1) }, '*%h of a literal';
refuses { store(:a) }, 'of a bare colonpair';
refuses { store(a => $v + 1) }, 'of an expression';
is store(a => $v), 2, 'an entry from a variable is writable';
sub slice(*%h) { %h<a b> = 4, 5; %h<b> }
refuses { slice(a => 1) }, 'a slice that names a bare entry';
is slice(c => 1), 5, 'a slice of new keys';
sub undef(*%h) { %h<a> //= 3; %h<c> //= 4; %h }
is-deeply undef(a => 1), { a => 1, c => 4 }, '//= leaves a defined entry alone';
sub reassign(*%h) { %h = a => 3; %h<a> = 4; %h<a> }
is reassign(a => 1), 4, 'an assignment to the whole hash makes containers';
sub remove(*%h) { %h<a>:delete; %h<a> = 4; %h<a> }
is remove(a => 1), 4, 'and so does a deleted key';
sub copy(*%h is copy) { %h<a> = 4; %h<a> }
is copy(a => 1), 4, 'is copy has its own containers';

class C {
    has $.a is rw;
    has @.l;
    method store(*%h) { %h<a> = 2 }
    method new(*%h) { my $x := %h<a>; self.bless(|%h) }
}
refuses { C.store(a => 1) }, '*%h of a method';
is C.store(a => $v), 2, 'of a method, from a variable';
my $c = C.new(a => 1, l => [1, 2]);
$c.a = 4;
$c.l.push(3);
is $c.a, 4, 'an attribute built from such an entry is writable';
is-deeply $c.l, [1, 2, 3], 'so is an array attribute';

my $block = -> *%h { %h<a> = 2 };
refuses { $block(a => 1) }, '*%h of a pointy block';

sub implicit { @_[0] = 3; @_[0] }
refuses { implicit(1) }, '@_ of a sub';
is implicit($v), 3, '@_ of a sub, from a variable';
sub implicit-named { %_<a> = 3; %_<a> }
refuses { implicit-named(a => 1) }, '%_ of a sub';
my $positional = { @_[0] = 3 };
refuses { $positional(1) }, '@_ of a block';
my $named = { %_<a> = 3 };
refuses { $named(a => 1) }, '%_ of a block';
sub shifted { my $first = @_.shift; $first = 9; @_.push(3); @_[*-1] = 4; ($first, @_[*-1]) }
is-deeply shifted(1), (9, 4), 'shift and push on @_ work';

# A block that only writes `@_` has an `@_` of its own.
sub outer { my $inner = { @_[0] = 9 }; my $n = 1; $inner($n); @_[0] }
is outer(1), 1, 'a block writing @_ leaves the @_ of its routine alone';

# Nor does it take the implicit slurpy of the block around it.
my $around = { my $inner = { @_[0] = 3; @_ }; my $n = 1; $inner($n) };
is-deeply $around(), [3], '@_ of a block in a block is its own writable array';
my $around-literal = { my $inner = { @_[0] = 3 }; $inner(1) };
refuses { $around-literal() }, '@_ of a block in a block, from a literal';
my $around-named = { my $inner = { %_.elems }; $inner(:a) };
is $around-named(), 1, '%_ of a block in a block is its own';

# The entries read as ordinary values.
sub reading(*%h) {
    my $x := %h<a>;
    is-deeply %h, { a => 1 }, 'is-deeply';
    is %h.gist, '{a => 1}', '.gist';
    is-deeply %h.values.List, (1,), '.values';
    is-deeply %h.pairs.List, (a => 1,), '.pairs';
    ok %h<a> ~~ Int, 'smartmatch';
    ok %h<a> === 1, '===';
}
reading(a => 1);
sub relay(*%h) { my $x := %h<a>; receive(|%h) }
sub receive(:$a is copy) { $a = 7; $a }
is relay(a => 1), 7, 'an entry passed on fills an `is copy` parameter';

# A block around it owns `@_` / `%_` from the first read of it on, or when its
# signature declares it.
is (-> *@_ { (1, 2).map({ $_ + @_.elems }).join(',') })(4, 5, 6), '4,5',
    'a declared *@_ of a pointy block is seen by a block in it';
is (-> *%_ { { %_.elems }() })(:a, :b), 2, '... and a declared *%_';
is { @_.elems; { @_.elems }() }(1, 2), 2, 'a block reads the @_ read before it';
is { %_.elems; { %_.elems }() }(:a, :b), 2, '... and the %_';
is { my $n = { @_.elems }(); $n ~ @_.elems }(1, 2), '02', 'but not one read only later';

# `.raku` tells an entry without a Scalar by the short Boolean form.
is { %_.raku }(:a), '{:a}', 'a bare Boolean entry in .raku';

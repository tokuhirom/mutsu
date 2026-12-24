use v6;
use Test;

# What a call may not pass: a named argument to a block whose only parameter is
# the implicit `$_`, and the result of a native assignment to `is rw` (#23590).

plan 22;

my $block = { $_ };
throws-like { $block(foo => 1) }, Exception, message => /'Unexpected named argument \'foo\' passed'/,
    'a named argument to a bare block';
throws-like { $block.(foo => 1) }, Exception, message => /Unexpected/, 'with .()';
throws-like { $block(|{ foo => 1 }) }, Exception, message => /Unexpected/, 'from a slipped hash';
throws-like { { 1 }(foo => 1) }, Exception, message => /Unexpected/, 'to a block literal';
throws-like { 3.&$block(foo => 1) }, Exception, message => /Unexpected/, 'with .&';
{
    my &named = { $_ };
    throws-like { named(foo => 1) }, Exception, message => /Unexpected/, 'to a & variable';
    sub taker(&c) { c(:x) }
    throws-like { taker { 1 } }, Exception, message => /Unexpected/, 'to a & parameter';
}
is-deeply $block((a => 1)), (a => 1), 'a Pair in parentheses is positional';
my $pair = (a => 1);
is-deeply $block($pair), (a => 1), 'so is one in a variable';
is-deeply $block('a' => 1), (a => 1), 'and one with a quoted key';
is-deeply { %_ }(foo => 1), { foo => 1 }, 'a block that reads %_ takes named arguments';
throws-like { { @_ }(1, foo => 1) }, Exception, message => /Unexpected/, 'one that reads @_ does not';
is { $:foo }(foo => 1), 1, 'a named placeholder takes its own';
is (a => 1, b => 2).map({ .key }).join, 'ab', 'the elements a map hands over are positional';

sub set-int(int $x is rw) { $x = 5 }
sub set-any($x is rw) { $x = 5 }
my int $native;
throws-like { set-int($native = 1) }, X::Parameter::RW, 'a native assignment has no container';
throws-like { set-int(($native = 1)) }, X::Parameter::RW, '... in parentheses';
throws-like { set-any(($native = 1)) }, X::Parameter::RW, '... for an untyped parameter';
set-int($native);
is $native, 5, 'the variable itself has one';
my $boxed;
set-any(($boxed = 1));
is $boxed, 5, 'the assignment to an ordinary scalar has one too';

throws-like 'sub f(Int:foo $x) { }', X::InvalidTypeSmiley, line => 1, 'an invalid smiley has a line';
subtest 'an invalid smiley is refused everywhere a type is written' => {
    plan 7;
    for 'my Int:foo $x;', 'class A { has Int:foo $.x }', 'sub f(--> Int:DU) { }',
        'sub f() returns Int:foo { }', 'subset S of Int:foo;', '-> Int:foo $x { }',
        'for 1 -> Int:foo $x { }' {
        throws-like $_, X::InvalidTypeSmiley, $_;
    }
}

# A native `is rw` parameter holds a reference, which its assignment leaves
# (JSON::Fast hands `$pos = $pos + 1` on to the next parser this way).
{
    sub inner(int $pos is rw) { $pos = $pos + 1 }
    sub outer(int $pos is rw) { inner($pos = $pos + 1); $pos }
    my int $i = 0;
    is outer($i), 2, 'assigning a native rw parameter passes the reference on';
}

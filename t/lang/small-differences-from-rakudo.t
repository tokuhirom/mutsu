use Test;

# `:delete`, capture items, slipped named arguments, lazy arrays and a few
# compile-time refusals, as rakudo 2026.11 has them.
plan 32;

{
    my %h = 2 => 1, 3 => 1, 9 => 1;
    is-deeply %h{2..5}:delete, (1, 1, Any, Any), 'a Range deletes the key of each item';
    is-deeply %h, {9 => 1}, '... and only those';
    my $h = {2 => 1, 3 => 1, 9 => 1};
    $h{2..3}:delete;
    is $h.keys, '9', '... through a scalar too';
}
{
    my %h{Any} = (Int) => 1;
    my $h = %h;
    is $h{Int}:delete, 1, 'a type object is a key of an object hash held in a scalar';
    is $h.elems, 0, '... and is removed';
}

module M {
    class K { };
    class S { has Array[K] $.a = Array[K].new };
    our sub made { S.new.a.^name }
}
is M::made(), 'Array[M::K]', 'a type argument names a class of the enclosing module';

is-deeply \(1, slip(2, 3)).elems, 2, 'a Slip is one item of a capture';
is \(1, slip(2, 3)).raku, '\(1, slip(2, 3))', '... and shows as itself';
is \(|(1, 2), 3).elems, 3, 'a `|` argument is flattened';

class Plain { }
class Text is Cool { method Str { 'aXa' } }
throws-like { my $x = Plain.new; $x ~~ tr/a/b/ }, X::Method::NotFound, method => 'trans',
    'tr/// on an object that is no Cool';
lives-ok { my $x = 'aXa'; $x ~~ tr/a/b/; $x eq 'bXb' or die }, 'tr/// on a Str';

{
    my @a;
    my $pair = (a => 1);
    my %named = a => 1;
    my $capture = \(3, :b(2));
    for (push => { push @a, |$pair }, append => { append @a, |$pair },
         unshift => { unshift @a, |$pair }, prepend => { prepend @a, |$pair }) {
        throws-like .value, X::Multi::NoMatch, "{.key} takes no named argument from a pair";
    }
    throws-like { push @a, |%named }, X::Multi::NoMatch, '... nor from a hash';
    throws-like { push @a, |$capture }, X::Multi::NoMatch, '... nor from a capture';
    is-deeply @a, [], 'nothing was added';
    my %none;
    push @a, 1, |%none;
    is-deeply @a, [1], 'an empty hash brings no argument';
    my $list = (2, 3);
    push @a, |$list;
    is-deeply @a, [1, 2, 3], 'the items of a list are pushed';
    @a.push(|$pair);
    is-deeply @a, [1, 2, 3], 'the method ignores a named argument';
}

throws-like '{ let $gone = 3 } if 0', X::Undeclared, symbol => '$gone', 'let of an undeclared variable';
throws-like 'sub f { temp @gone = 3 }', X::Undeclared, symbol => '@gone', 'temp of an undeclared variable';
{
    my $x = 1;
    { temp $x = 3; is $x, 3, 'temp of a declared variable' }
    is $x, 1, '... is undone';
}
throws-like 'my $s = sub ($self: $x) { 1 }', X::Syntax::Signature::InvocantNotAllowed,
    'an anonymous sub takes no invocant';
lives-ok { EVAL 'my $m = method ($self: $x) { 1 }' }, '... but a method does';

{
    my @r = lazy 1..3;
    throws-like { @r.List }, X::Cannot::Lazy, message => 'Cannot .List a lazy list onto a Array',
        '.List of a lazy array';
    is @r.list[1], 2, '.list of it is fine';
    is (1..*).List[2], 3, '.List of a lazy range is fine';
}
is $*THREAD.name, 'Initial thread', 'the initial thread has a name';
is (await start { $*THREAD.name }) eq 'Initial thread', False, '... which is not that of a worker';

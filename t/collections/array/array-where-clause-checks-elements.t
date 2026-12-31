use Test;

# The `where` of an array or a hash variable is about its elements (#25852).

plan 24;

my constant Refused = X::TypeCheck::Assignment;

throws-like { my @a where { .elems < 1 } = 1, 2 }, Refused, 'an array';
throws-like { my %h where { .elems < 1 } = a => 1 }, Refused, 'a hash';
throws-like { my Int @a where * > 1 = 2, 1 }, Refused, 'with a type';
throws-like { my @a where Str = 1, 2 }, Refused, 'a type as the clause';

{
    my @a where * > 1 = 2, 3;
    is-deeply @a.List, (2, 3), 'elements it accepts';
    throws-like { @a[0] = 1 }, Refused, 'an element assignment';
    throws-like { @a.push(1) }, Refused, 'push';
    throws-like { @a = 5, 1 }, Refused, 'an assignment';
    @a.push(7);
    is @a.elems >= 1, True, 'a push it accepts';
    is @a.tail, 7, '... is stored';
}
{
    my Int %h where * > 1;
    %h<a> = 2;
    throws-like { %h<b> = 1 }, Refused, 'a hash element';
    throws-like { %h = c => 0 }, Refused, 'a hash assignment';
    is %h<a>:exists || %h.elems == 0, True, 'the hash stays usable';
}
{
    my @seen;
    my @a where { @seen.push($_); True } = 1, 2;
    is-deeply @seen.Set, set(1, 2), 'the clause sees the elements';
}
{
    my %h{Int} where * > 1;
    %h{5} = 2;
    is-deeply %h.keys.List, (5,), 'a hash with a key type';
    throws-like { %h{6} = 1 }, Refused, '... checks its values';
    dies-ok { %h<x> = 2 }, '... and its keys';
}
{
    my @a where { True };
    is @a.elems, 0, 'no elements';
    like @a.^name, /^ 'Array[<anon>]' $/, 'the name of its type';
    nok @a.of =:= Mu, 'its element type';
}
throws-like { our @o where * > 1 = 1, 2 }, Refused, 'our';
throws-like { state @s where * > 1 = 1, 2 }, Refused, 'state';
throws-like { my (@l where * > 1) = 1, 2 }, Refused, 'in a list of declarations';
throws-like { if 1 { my @b where * > 1 = 1; @b } }, Refused, 'in a branch';

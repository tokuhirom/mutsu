use Test;

# A role mixed into `@a.VAR` or `%h.VAR` is the array's or hash's own, and
# stays when the contents change. Rakudo agrees with every answer here.

plan 14;

role Doc[$text] { has $.doc is rw = $text }
multi trait_mod:<is>(Variable:D $v, Str:D :$doc!) { $v.var.VAR does Doc[$doc] }

{
    my @a;
    @a.VAR does Doc['a'];
    @a = 1, 2;
    is @a.doc, 'a', 'the role is in the array';
    is-deeply @a.List, (1, 2), '... which keeps working';
    is @a.gist, '[1 2]', '... and its text';
}
{
    my %h;
    %h.VAR does Doc['h'];
    %h = k => 1;
    is %h.doc, 'h', 'the role is in the hash';
    is %h.gist, '{k => 1}', '... which keeps working';
}
{
    my @b is doc('t');
    is @b.gist, '[]', 'a trait on an array leaves it an array';
    @b = 3, 4;
    is @b.VAR.doc, 't', 'the role a trait mixes in stays';
    is @b.elems, 2, '... with the elements';
    sub again { @b = 5, 6, 7; @b.VAR.doc ~ @b.elems }
    is again(), 't3', '... in a sub';
    is again(), 't3', '... called twice';
}
{
    my %c is doc('t');
    %c = k => 5;
    is %c.VAR.doc, 't', 'the same for a hash';
    is %c<k>, 5, '... and its values';
}
{
    my $s is doc('t');
    is $s.VAR.doc, 't', 'a role on the Scalar of a variable';
    my @plain = 1, 2;
    nok @plain.VAR ~~ Doc, 'another array has no role';
}

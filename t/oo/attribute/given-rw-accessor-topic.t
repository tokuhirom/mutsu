use Test;

# #20067: a `given` or `with` whose topic is an `is rw` accessor call aliases
# the attribute's container, so `$_ = ...` writes the attribute and `.VAR`
# is its Scalar. A read-only accessor still binds the value. Expectations
# are rakudo 2026.11's.

plan 9;

class D { has $.a is rw = 1; has $.ro = 1; has @.l = 1, 2 }

{
    my $d = D.new;
    given $d.a { is .VAR.^name, 'Scalar', 'given over an rw accessor: its Scalar'; $_ = 5 }
    is $d.a, 5, '... and the assignment writes the attribute';
}
{
    my $d = D.new;
    given $d.a { $_++ }
    is $d.a, 2, '... an increment too';
}
{
    my $d = D.new;
    with $d.a { $_ = 7 }
    is $d.a, 7, 'with over an rw accessor writes the attribute';
}
{
    my $d = D.new;
    given $d.ro { is .VAR.^name, 'Int', 'a read-only accessor binds the value' }
    throws-like { given $d.ro { $_ = 2 } }, Exception, message => /'immutable value'/,
        '... which cannot be assigned';
    is $d.ro, 1, '... and the attribute is unchanged';
}
{
    my $d = D.new;
    given $d.l { .push: 3 }
    is-deeply $d.l, [1, 2, 3], 'an array accessor: the Array itself';
}
{
    my @a = 1, 2;
    given @a.elems { is .VAR.^name, 'Int', 'another method: the value' }
}

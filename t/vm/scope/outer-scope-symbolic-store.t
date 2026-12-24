use Test;

# Stores through a symbolic name reach the variable it spells (#23450).

plan 51;

# A name that starts with a scope.
{
    my $d = 1;
    { $::('OUTER::d') = 2 }
    is $d, 2, q[$::('OUTER::d')];
    $::('MY::d') = 3;
    is $d, 3, q[$::('MY::d')];
    { $::('LEXICAL::d') = 4 }
    is $d, 4, q[$::('LEXICAL::d')];
    { $::('OUTERS::d') = 5 }
    is $d, 5, q[$::('OUTERS::d')];
    { $::('OUTER')::d = 6 }
    is $d, 6, q[$::('OUTER')::d];
    my $k = 'd';
    { $::("OUTER::$k") = 7 }
    is $d, 7, q[$::("OUTER::$k")];
    { $::('OUTER::' ~ $k) = 8 }
    is $d, 8, q[$::('OUTER::' ~ $k)];
    dies-ok { $::('MY::nosuch') = 1 }, 'a name the scope lacks';
}
{
    my sub f { $::('CALLER::d') = 3 }
    my sub g { my $d is dynamic = 1; f; $d }
    is g, 3, q[$::('CALLER::d')];
    my sub h { my $d = 1; f; $d }
    throws-like { h }, X::Caller::NotDynamic, '... of a variable that is not dynamic';
}

my $k = 'd';

# The variable's type and container.
{
    my Int $d = 1;
    throws-like { $::($k) = "x" }, X::TypeCheck::Assignment, 'the type is checked';
    throws-like { $::('d') = "x" }, X::TypeCheck::Assignment, '... for a literal name too';
    is $d, 1, '... and nothing was stored';
    $::($k) = 5;
    is $d, 5, 'a value of the type';
}
{
    my Int() $d = 1;
    $::($k) = "7";
    is-deeply $d, 7, 'a coercion type converts';
}
{
    my $d = 1;
    {
        my $d = 2;
        $::($k) = 5;
        is $d, 5, 'the innermost variable of that name';
    }
    is $d, 1, '... and not the one around it';
}
{
    my sub f($d) { $::($k) = 5 }
    dies-ok { f 1 }, 'a read-only parameter';
    my sub g($d is copy) { $::($k) = 5; $d }
    is g(1), 5, 'a copied parameter';
}

# Arrays and hashes.
{
    my @d = 1;
    my @alias := @d;
    @::($k) = 3, 4;
    is-deeply @d, [3, 4], '@::($k) = LIST';
    is-deeply @alias, [3, 4], '... into the same array';
    @::('d') = 5, 6;
    is-deeply @d, [5, 6], q[@::('d') = LIST];
    my sub f { @::($k) = 7, 8 }
    f;
    is-deeply @d, [7, 8], '... from a routine';
}
{
    my Int @d = 1;
    throws-like { @::($k) = "a" }, X::TypeCheck::Assignment, 'the element type is checked';
}
{
    my %d = a => 1;
    %::($k) = b => 4;
    is-deeply %d, {b => 4}, '%::($k) = LIST';
}
{
    my class A { our @x = 1; our $y = 1 }
    @A::x = 1;
    @::('A::x') = 5, 6;
    is-deeply @A::x, [5, 6], 'an array of a package';
}

# Steps and operator assignments.
{
    my $d = 1;
    is $::($k)++, 1, '$::($k)++ answers the old value';
    is $d, 2, '... and stores the new one';
    is ++$::($k), 3, '++$::($k)';
    $::($k)--;
    is $d, 2, '$::($k)--';
    $::($k) += 5;
    is $d, 7, '$::($k) += 5';
    $::($k) ~= 5;
    is $d, '75', '$::($k) ~= 5';
    $::($k) .= flip;
    is $d, '57', '$::($k) .= flip';
    $::($k) = 0;
    $::($k) ||= 4;
    is $d, 4, '$::($k) ||= 4';
    $::($k) max= 9;
    is $d, 9, '$::($k) max= 9';
}
{
    my $d;
    $::($k) //= 5;
    is $d, 5, '$::($k) //= 5';
    $::($k) //= 6;
    is $d, 5, '... keeps a defined value';
}

# The name and the value are evaluated once.
{
    my ($d, $e) = 1, 2;
    my ($names, $values) = 0, 0;
    my sub name { $names++; 'd' }
    $::(name()) = $values++;
    is $d, 0, 'the value';
    is-deeply ($names, $values), (1, 1), 'evaluated once each';
    my @a = 1, 2;
    $::($k) = @a;
    $d.push(3);
    is-deeply @a, [1, 2, 3], 'an array held by the variable is the array';
}

# Names only the run time knows in OUR:: and DYNAMIC::.
{
    our $sym-our = 1;
    my $key = '$sym-our';
    OUR::{$key} = 3;
    is $sym-our, 3, 'OUR::{$key} = 3';
    my $member = 'sym-member';
    OUR::{$member} = 4;
    is OUR::<sym-member>, 4, 'OUR::{$key} with no sigil is a member of the package';
    my $routine = '&sym-routine';
    OUR::{$routine} = sub { 6 };
    is OUR::<&sym-routine>(), 6, '... and OUR::{$key} a routine';
    my $*sym-dyn = 1;
    my $dyn = '$*sym-dyn';
    DYNAMIC::{$dyn} = 3;
    is $*sym-dyn, 3, 'DYNAMIC::{$dyn} = 3';
    my sub f { DYNAMIC::{$dyn} = 4 }
    f;
    is $*sym-dyn, 4, '... from a routine';
}

# A nested group is a nested list.
{
    my sub f { my ($x, ($y, $z)) }
    is-deeply f(), (Any, (Any, Any)), 'my ($x, ($y, $z))';
    my sub g { my ($x, ($y, ($a, $b)), $z) }
    is-deeply g(), (Any, (Any, (Any, Any)), Any), '... two levels deep';
    my ($p, (@q, $r));
    @q.push(1);
    $r = 2;
    is-deeply (@q, $r), ([1], 2), 'its variables are declared';
}

{
    my ($a, $b);
    for <a b> -> $n { $::($n) = $n x 2 }
    is "$a $b", 'aa bb', 'each round names its own variable';
}
{
    my $x = 1;
    my $r = ($::('x') = 5);
    is $r, 5, 'the value of the store';
    await start { $::('x') = 6 };
    is $x, 6, 'a store from another thread';
}

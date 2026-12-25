use v6;
use Test;

# A key of a package's stash that spells no symbol, because it holds a `::` or
# a second sigil, names an entry of its own.

plan 34;

{
    my class T { }
    T::{q[$x::y]} = 5;
    is T::{q[$x::y]}, 5, 'a key with a :: is read back';
    is-deeply T::.keys.List, (q[$x::y],), '... and listed as written';
    ok T::{q[$x::y]}:exists, '... and exists';
    T::{q[$x::y]} = 6;
    is T::{q[$x::y]}, 6, '... and is assigned again';
    is (T::{q[$x::y]}:delete), 6, ':delete answers the value';
    nok T::{q[$x::y]}:exists, '... and removes the entry';
    is T::.elems, 0, '... which is not listed any more';
}
{
    my class U { }
    U::{q[$$]} = 3;
    is U::{q[$$]}, 3, 'the key $$ is read back';
    U::{q[$$]}:delete;
    nok U::{q[$$]}:exists, '... and deleted';
    U::{q[$$x]} = 4;
    is U::{q[$$x]}, 4, 'the key $$x is read back';
    U::{q[@a::b]} = [1, 2];
    is-deeply U::{q[@a::b]}, [1, 2], 'an array\'s key takes an assignment';
    U::{q[a::b::c]} = 7;
    is U::{q[a::b::c]}, 7, 'a key without a sigil';
    U::{q[::x]} = 8;
    is U::{q[::x]}, 8, 'a key that starts with ::';
    U::{q[$z::]} = 9;
    is U::{q[$z::]}, 9, 'a key that ends with ::';
    is-deeply U::.keys.sort.List, ('$$x', '$z::', '::x', '@a::b', 'a::b::c'), 'all are listed';
}
{
    my class V { }
    my $key = '$x::y';
    V::{$key} = 5;
    is V::{$key}, 5, 'a key known at run time';
    V::{$key}++;
    is V::{q[$x::y]}, 6, '... is incremented';
    is-deeply V::.pairs.List, ($key => 6,), '... and is in the pairs';
    V::{$key} := 8;
    is V::{$key}, 8, '... and bound';
    V::.BIND-KEY(q[$b::c], 9);
    is V::{q[$b::c]}, 9, 'BIND-KEY';
    V.WHO{q[$d::e]} = 10;
    is V::{q[$d::e]}, 10, 'an entry of .WHO';
}
{
    my $stash = (my class W { our $q = 1 }).WHO;
    $stash{q[$k::l]} = 4;
    is $stash{q[$k::l]}, 4, 'through a stash in a variable';
    is-deeply W::.keys.sort.List, ('$k::l', '$q'), '... beside a variable of the package';
    $stash{q[$k::l]}++;
    is W::{q[$k::l]}, 5, '... and incremented';
    is $stash{q[$new]}++, 0, 'incrementing a key that is not there yet';
    is $stash{q[$new]}, 1, '... makes it';
    $stash{q[$q]}--;
    is $W::q, 0, 'a variable of the package is stepped in place';
}
{
    OUR::{q[$lit::our]} = 5;
    is OUR::{q[$lit::our]}, 5, 'OUR::';
    ok OUR::.keys.grep('$lit::our'), '... lists the key';
    GLOBAL::{q[$lit::global]} = 6;
    is GLOBAL::{q[$lit::global]}, 6, 'GLOBAL::';
}

# The setting's topic
{
    ok CORE::<$_>:exists, 'CORE:: has a $_';
    my sub set-topic() { $CORE::_ = 3 }
    set-topic;
    is $CORE::_, 3, '$CORE::_ is set in a routine';
    is CORE::<$_>, 3, '... and CORE::<$_> reads it';
    is-deeply ($CORE::_, CORE::<$_>), (3, 3), '... also as an item of a list';
}

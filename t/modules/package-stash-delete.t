use Test;

# `:delete` on the stash of a package takes the symbol out of it; the code of
# the package keeps the variable it declared (#23575).

plan 49;

{
    package Vars {
        our $q = 4;
        our @a = 1, 2;
        our %h = k => 1;
        our sub read { $q }
        our sub write { $q = 6 }
        our sub list { @a }
        our sub grow { %h<l> = 2; %h.elems }
    }
    is Vars::<$q>:delete, 4, 'a scalar: the delete answers its value';
    nok Vars::<$q>:exists, '... which is gone from the stash';
    nok $Vars::q.defined, '... and by its qualified name';
    nok Vars::.keys.grep('$q'), '... and from the keys';
    is Vars::read(), 4, '... but the code of the package still has it';
    Vars::write();
    is Vars::read(), 6, '... and can assign it';
    nok Vars::<$q>:exists, '... which does not bring the symbol back';
    $Vars::q = 1;
    ok Vars::<$q>:exists, 'a store to the qualified name does';
    is $Vars::q, 1, '... with that value';
    is Vars::read(), 6, '... while the package keeps its own variable';

    is-deeply (Vars::<@a>:delete), [1, 2], 'an array';
    is-deeply Vars::list(), [1, 2], '... which the package still has';
    nok @Vars::a.defined, '... and its qualified name finds nothing';
    is-deeply (Vars::<%h>:delete), {k => 1}, 'a hash';
    is Vars::grow(), 2, '... which the package still has';
    nok Vars::<%h>:exists, '... and is gone from the stash';
}

{
    package Code { our sub f { 7 }; our sub g { f() }; class U { } }
    is (Code::<&f>:delete)(), 7, 'a routine';
    nok Code::<&f>:exists, '... which is gone';
    is Code::g(), 7, '... but not for the code of the package';
    Code::<&f> := sub { 8 };
    is Code::<&f>(), 8, 'another one can be bound';
    is (Code::<U>:delete).^name, 'Code::U', 'a class';
    nok Code::<U>:exists, '... which is gone';
    nok Code::.keys.grep('U'), '... from the keys too';
}

{
    package Many { our $q = 4; our $r = 5; our $s = 6; our $t = 7; our $u = 8 }
    is-deeply (Many::<$q $r>:delete).List, (4, 5), 'a slice';
    is Many::.elems, 3, '... takes both';
    is (Many::<$s>:delete:k), '$s', ':delete:k';
    nok Many::<$s>:exists, '... deletes';
    ok (Many::<$t>:delete:exists), ':delete:exists';
    nok Many::<$t>:exists, '... deletes';
    is Many.WHO.DELETE-KEY('$u'), 8, '.WHO.DELETE-KEY';
    is Many::.elems, 0, '... deletes';
    cmp-ok (Many::<$none>:delete), '===', Any, 'a symbol that is not there answers Any';
}

{
    package Held { our $q = 4; our $r = 5 }
    is (Held.WHO<$q>:delete), 4, 'through .WHO';
    nok Held::<$q>:exists, '... from the package';
    my %h := Held::;
    is (%h<$r>:delete), 5, 'through a stash bound to a variable';
    nok Held::<$r>:exists, '... from the package';
}

{
    is EVAL('$Vars::made = 3; Vars::<$made>:delete'), 3, 'a variable made from outside';
    nok Vars::<$made>:exists, '... is gone';
    $PROCESS::stash-delete = 4;
    PROCESS::<$stash-delete>:delete;
    nok PROCESS::<$stash-delete>:exists, 'PROCESS:: too';
    nok $*stash-delete.defined, '... so $*x does not find it';
    my $x = 3;
    throws-like { MY::<$x>:delete }, Exception, message => /'Can not remove values from a PseudoStash'/,
        'a lexical scope refuses';
}

{
    module Kept {
        our @list = 1, 2;
        our $count = 3;
        our sub grow { @list.push(9); @list.elems }
        our sub refill { @list = 7, 8; @list.join(',') }
        our sub up { $count++; $count }
    }
    my @list = <x y z>;
    my $count = 100;
    is Kept::grow(), 3, 'the package changes its array';
    Kept::<@list>:delete;
    Kept::<$count>:delete;
    is Kept::grow(), 4, '... and the same one once it was deleted from the stash';
    is Kept::refill(), '7,8', '... by an assignment too';
    is Kept::grow(), 3, '... which it keeps';
    is Kept::up(), 4, 'a deleted scalar is still written by its package';
    is Kept::up(), 5, '... each time';
    is-deeply @list, ['x', 'y', 'z'], "the caller's array of the name is not touched";
    is $count, 100, '... nor its scalar';
}

use Test;

# `GLOBAL::Name` is the package's class where a `my class Name` hides it (#23445).

plan 28;

class Inner { method z { 'outer' } }
{
    my class Inner { method z { 'inner' }; has $.val }

    is Inner.z, 'inner', 'the short name is the lexical class';
    is GLOBAL::Inner.z, 'outer', 'GLOBAL::Inner';
    is OUR::Inner.z, 'outer', 'OUR::Inner';
    is GLOBAL::<Inner>.z, 'outer', 'GLOBAL::<Inner>';
    is ::('GLOBAL::Inner').z, 'outer', q[::('GLOBAL::Inner')];
    is GLOBAL::Inner.new.z, 'outer', 'an instance';
    nok GLOBAL::Inner === Inner, 'they are two classes';

    my GLOBAL::Inner $x;
    is $x.z, 'outer', 'the type of a variable';
    $x = GLOBAL::Inner.new;
    is $x.z, 'outer', '... which takes an instance';
    throws-like { $x = Inner.new }, X::TypeCheck::Assignment, '... and refuses the other class';
    my GLOBAL::Inner $y .= new;
    is $y.z, 'outer', '.= new';
    is $x.VAR.of.^name, 'Inner', '.VAR.of';
    is $x.VAR.of.z, 'outer', '... is the class of the package';
    my GLOBAL::Inner @a = GLOBAL::Inner.new;
    is @a[0].z, 'outer', 'an element type';
    is @a.^name, 'Array[Inner]', '... and the name of the array';
    throws-like { @a.push(Inner.new) }, X::TypeCheck::Assignment, '... refuses the other class';
    is @a.of.z, 'outer', '.of';
    my GLOBAL::Inner %h = a => GLOBAL::Inner.new;
    is %h<a>.z, 'outer', 'the values of a hash';

    my sub f(GLOBAL::Inner $p) { $p.z }
    is f(GLOBAL::Inner.new), 'outer', 'a parameter';
    ok GLOBAL::Inner.new ~~ GLOBAL::Inner, 'smartmatch';
    nok Inner.new ~~ GLOBAL::Inner, '... with an instance of the other class';
    nok GLOBAL::Inner.new ~~ Inner, '... and the reverse';

    my class Holder { has GLOBAL::Inner $.i; has Array[Inner] $.list is rw }
    is Holder.new(i => GLOBAL::Inner.new).i.z, 'outer', 'an attribute';
    is Holder.new(list => Array[Inner].new(Inner.new)).list[0].z, 'inner',
        'an attribute whose type argument is the lexical class';
    my $h = Holder.new;
    $h.list = Array[Inner].new(Inner.new);
    is $h.list.elems, 1, '... assigned later';
}
{
    my constant Inner = 3;
    is GLOBAL::Inner.z, 'outer', 'behind a constant';
}
module M {
    class I { method z { 'package' } }
    {
        my class I { method z { 'lexical' } }
        is OUR::I.z, 'package', 'OUR:: in a module';
        is M::I.z, 'package', '... and the qualified name';
    }
}

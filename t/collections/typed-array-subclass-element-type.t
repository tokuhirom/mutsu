use Test;

# An instance of `class A is Array[Int]` checks its elements as the
# parameterized parent does, and is a Positional[Int] (#23265).

plan 41;

class Ints is Array[Int] { }
class SubInts is Ints { }
class Counts is Hash[Int] { }
class Defined is Array[Int:D] { }
class Plain is Array { }

sub refused(&code, Str $what) {
    throws-like &code, X::TypeCheck::Assignment, $what,
        message => /'expected Int but got Str ("x")'/;
}

refused { my $i = Ints.new; $i[0] = 'x' }, 'an element store';
refused { my $i = Ints.new; $i[0, 1] = 1, 'x' }, 'a slice store';
refused { my $i = Ints.new; $i.push('x') }, 'push';
refused { my $i = Ints.new; $i.append(1, 'x') }, 'append';
refused { my $i = Ints.new; $i.unshift('x') }, 'unshift';
refused { Ints.new(1, 'x') }, 'the constructor';
refused { my @i is Ints = 1, 'x' }, 'a variable of the class';
refused { my @i is Ints; @i[0] = 'x' }, 'an element of such a variable';
refused { my $i = SubInts.new; $i[0] = 'x' }, 'a class further down';
refused { my $h = Counts.new; $h<a> = 'x' }, 'a key store';
refused { my $h = Counts.new; $h<a b> = 1, 'x' }, 'a key slice store';
refused { my $h = Counts.new; $h.push: (a => 'x') }, 'push on a hash';
throws-like { my $i = Defined.new(1); $i[0] = Int }, X::TypeCheck::Assignment,
    'an undefined element where the parent wants a defined one';

{
    my $i = Ints.new(1, 2);
    try $i[0] = 'x';
    is $i[0], 1, 'a refused store leaves the element';
    $i[0] = 5;
    is $i[0], 5, 'a fitting one lands';
    $i[4] = 7;
    is $i[3].raku, 'Int', 'a gap reads as the element type';
    is $i.elems, 5, 'and the array grew';
    $i[0] = Nil;
    is $i[0].raku, 'Int', 'Nil resets to the element type';
}

is Ints.new.of.raku, 'Int', '.of of an instance';
is Counts.new.of.raku, 'Int', '.of of a hash instance';
ok Ints.new ~~ Array[Int], 'an instance is an Array[Int]';
ok Ints.new ~~ Positional[Int], 'and a Positional[Int]';
nok Ints.new ~~ Positional[Str], 'but no Positional[Str]';
ok Counts.new ~~ Associative[Int], 'a hash instance is an Associative[Int]';
ok Ints ~~ Positional[Int], 'the type object too';
nok Plain.new ~~ Positional[Int], 'an unparameterized parent gives none';

sub ints(Int @a) { @a.elems }
sub counts(Int %h) { %h.elems }
multi which(Str @a) { 'Str' }
multi which(Int @a) { 'Int' }
is ints(Ints.new(1, 2)), 2, 'binds to an Int @ parameter';
is counts(Counts.new), 0, 'binds to an Int % parameter';
is which(Ints.new(1)), 'Int', 'and picks the multi candidate';
dies-ok { sub strs(Str @a) { }; strs(Ints.new(1)) }, 'a Str @ parameter refuses it';

is Ints.new([1, 2],).elems, 2, 'one Positional argument spreads';
is Ints.new(1, 2, 3).pop, 3, 'pop still works';

throws-like { my $i = Ints.new(1, 2); $i[* - 1] := 5 }, X::Bind::Slice,
    'a bind to a Whatever index names the class', message => 'Cannot bind to Ints slice';
throws-like { my @a = 1, 2; @a[* - 1] := 5 }, X::Bind::Slice,
    'and Array for a plain array', message => 'Cannot bind to Array slice';

# Assigning to an @ or % variable of the class stores into its instance.
{
    my @a is Ints = 1, 2;
    is @a.WHAT.raku, 'Ints', 'a variable of the class holds an instance';
    @a = 3, 4, 5;
    is @a.WHAT.raku, 'Ints', 'and keeps it when it is assigned to';
    is @a.elems, 3, 'with the new elements';
    throws-like { @a = 1, 'x' }, X::TypeCheck::Assignment, 'which are checked',
        message => /'expected Int but got Str'/;
    my @p is Plain = 1;
    @p = 2, 3;
    is @p.WHAT.raku, 'Plain', 'the same for an unparameterized parent';
    my %h is Counts = a => 1;
    %h = b => 2;
    is-deeply %h<b>, 2, 'a hash variable of a class';
    throws-like { %h = b => 'x' }, X::TypeCheck::Assignment, 'checks its values',
        message => /'expected Int but got Str'/;
}

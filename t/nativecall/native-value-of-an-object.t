use Test;
use NativeCall;

# A native variable, parameter or element takes from an object the native value
# it boxes: its `is box_target` attribute, or the address of a CPointer (#25140).

plan 43;

class Boxed {
    has int $!value is box_target;
    method set(int $value) { $!value = $value; self }
}
class BoxedNum { has num $!value is box_target; method set(num $v) { $!value = $v; self } }
class BoxedStr { has str $!value is box_target; method set(str $v) { $!value = $v; self } }
class Derived is Boxed { }
role Boxing { has int $!value is box_target; method set(int $v) { $!value = $v; self } }
class Composed does Boxing { }
class Handle is repr('CPointer') { }

my $boxed = Boxed.new.set(7);

{
    my int $declared = $boxed;
    is $declared, 7, 'a declaration';
    my int $assigned;
    $assigned = $boxed;
    is $assigned, 7, 'an assignment';
    my int $in-expression;
    my $result = ($in-expression = $boxed);
    is $result, 7, 'an assignment inside an expression';
    my int $listed;
    ($listed, my $rest) = $boxed, 2;
    is $listed, 7, 'a list assignment';
    my uint $unsigned = $boxed;
    is $unsigned, 7, 'an unsigned variable';
    my int8 $narrow = Boxed.new.set(300);
    is $narrow, 44, 'a narrow variable wraps the value';
    my int $derived = Derived.new.set(8);
    is $derived, 8, 'an object of a subclass';
    my int $composed = Composed.new.set(9);
    is $composed, 9, 'a box target composed from a role';
    my num $num = BoxedNum.new.set(1.5e0);
    is $num, 1.5e0, 'a num variable';
    my str $str = BoxedStr.new.set('q');
    is $str, 'q', 'a str variable';
}

{
    sub positional(int $x) { $x }
    sub sized(int8 $x) { $x }
    sub unsigned(uint $x) { $x }
    sub number(num $x) { $x }
    sub string(str $x) { $x }
    sub named(int :$x) { $x }
    sub copied(int $x is copy) { $x++; $x }
    sub defaulted(int $x = $boxed) { $x }
    sub constrained(int $x where 7) { $x }
    sub unpacked((int $x, $y)) { $x + $y }
    sub with-slurpy(*@rest, int :$x) { $x }

    is positional($boxed), 7, 'a positional parameter';
    is positional(|($boxed,)), 7, 'an argument out of a flattened list';
    is sized(Boxed.new.set(300)), 44, 'a sized parameter wraps the value';
    is unsigned($boxed), 7, 'an unsigned parameter';
    is number(BoxedNum.new.set(2.5e0)), 2.5e0, 'a num parameter';
    is string(BoxedStr.new.set('s')), 's', 'a str parameter';
    is named(x => $boxed), 7, 'a named parameter';
    is copied($boxed), 8, 'an `is copy` parameter';
    is defaulted(), 7, 'a default';
    is constrained($boxed), 7, 'a `where` clause sees the native value';
    is unpacked(($boxed, 1)), 8, 'a part of a sub-signature';
    is with-slurpy(1, x => $boxed), 7, 'a named parameter next to a slurpy one';

    my class Methods { method pos(int $x) { $x }; method named(int :$x) { $x } }
    is Methods.pos($boxed), 7, 'a parameter of a method';
    is Methods.named(x => $boxed), 7, 'a named parameter of a method';

    my &block = -> int $x { $x };
    is block($boxed), 7, 'a parameter of a block';
    is ($boxed, $boxed).map(-> int $x { $x + 1 }).join(','), '8,8', 'a block given to map';
    my @seen;
    for $boxed -> int $x { @seen.push: $x }
    for $boxed, $boxed -> int $x, int $y { @seen.push: $x + $y }
    is @seen.join(','), '7,14', 'the parameters of a for loop';

    multi chosen(int $x) { "int $x" }
    multi chosen(Any $x) { 'Any' }
    is chosen($boxed), 'Any', 'a multi candidate does not unbox to match';

    my $other = BoxedStr.new.set('s');
    throws-like { positional($other) }, Exception,
        'a parameter refuses an object that boxes another kind';
    throws-like { my int $x = $other }, Exception,
        message => /'cannot unbox to a native integer'/,
        'a variable refuses it too';
}

{
    my int @declared = $boxed, $boxed;
    is @declared.join(','), '7,7', 'the initializer of a native array';
    @declared = $boxed, 3;
    is @declared.join(','), '7,3', 'an assignment to a native array';
    my int @grown;
    @grown.append($boxed, 1);
    @grown.push($boxed, 2);
    @grown.splice(0, 1, $boxed, $boxed);
    is @grown.join(','), '7,7,1,7,2', 'several values added to a native array';
    throws-like { @grown.push($boxed) }, X::TypeCheck,
        'a push of one value matches its type instead';
    is array[int].new($boxed, 1).join(','), '7,1', 'array[int].new';
    my int @shaped[2] = $boxed, $boxed;
    is @shaped.join(','), '7,7', 'a shaped native array';
}

{
    my class Holder { has int $.x is rw }
    is Holder.new(x => $boxed).x, 7, 'a native attribute from .new';
    my $holder = Holder.new;
    $holder.x = $boxed;
    is $holder.x, 7, 'a store through an accessor';
}

{
    sub positional(int $x) { $x }
    my $handle = nativecast(Handle, Pointer.new(42));
    my int $address = $handle;
    is $address, 42, 'the address of a CPointer object in a variable';
    is positional($handle), 42, '... and in a parameter';
    my int $plain = Pointer.new(43);
    is $plain, 43, 'the address of a Pointer';
    is positional(Pointer.new(44)), 44, '... in a parameter';
    throws-like { my num $n = Pointer.new(42) }, Exception, 'a num variable refuses a Pointer';
}

use Test;
use lib $?FILE.IO.parent(2).add('lib-file-scalars');
use LooseNamesakes;
use ListedNamesakes;
use AssignedContainers;

# A module's routine assigns a whole container of its file. The container keeps
# its types, shape and default, and a variable of the name in the program is
# another variable.

my Str @a = "m";
my Str %h;
my num @n = 1e0;
my @s[2];
my @d;
my %k{Rat};
my &taken = { @a.push("q"); %h<q> = "q"; @n.push(1e0); @s[0] = 1; @d.push(1); %k{1.5} = 1 };
taken;

my @calls = &r1, &r2, &r3, &r4, &r5, &r6, &r7, &r8, &r9, &r10, &r11, &r12, &r13, &r14, &r15, &r16,
    &r17, &r18, &r19, &r20, &r21, &r22, &r23, &r24, &r25, &r26, &r27, &r28, &r29, &r30, &r31;
my @expected =
    q｢Array[Int].new(3, 4, 5)｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck｣,
    q｢array[int].new(3, 4)array[int]｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢[4, 7, 7, 1]7｣,
    q｢X:X::AdHoc｣,
    q｢Array.new(:shape(3,), [7, 8, Any])｣,
    q｢""""(),.12==>>BHaaabghs｣,
    q｢3｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢X:X::TypeCheck::Assignment｣,
    q｢Array.new(:shape(3,), [7, 8, Any])｣,
    q｢7｣,
    q｢Array[Int].new(5, 5, Int, Int, Int, Int, Int, Int, Int, 3)｣,
    q｢Hash[Int]｣,
    q｢Array[Int].new(Int)｣,
    q｢Array[Int].new(Int, 4)｣,
    q｢(my Any %{Int} = 2 => 1, 3 => 1)｣,
    q｢(my Any %{Rat} = 1.5 => 1, 2.5 => 3)｣,
    q｢(my Any %{Int} = 2 => 1, 3 => 1)｣,
    q｢Array[Int].new(Int, 4)｣,
    q｢$(my Int % = :a(4), :b(2))｣,
    q｢X:X::TypeCheck::Binding｣,
    q｢none｣;
for @calls.kv -> $i, &call {
    is (try call()) // 'none', @expected[$i], "routine { $i + 1 }";
}

is-deeply [@a], ["m", "q"], "the program's typed array is untouched";
is-deeply %h.pairs.List, (q => "q",), "the program's typed hash is untouched";
is @n.raku, 'array[num].new(1e0, 1e0)', "the program's native array is untouched";
is @s.raku, 'Array.new(:shape(2,), [1, Any])', "the program's shaped array is untouched";
is-deeply @d, [1], "the program's plain array is untouched";
is %k.raku, '(my Any %{Rat} = 1.5 => 1)', "the program's object hash is untouched";

# Two modules with an `our` variable of one name, the first without `unit`.
is no-args, '[3]', 'a routine without parameters reads its own module';
is with-args(1), '[3]', 'so does one with a parameter';
is own-my, '[3]', 'and one with a variable of its own';
is edits, 2, 'an edit reaches its own module';
is hash-read, '{:b(2)}', 'a hash as well';
is hash-edit(1), '{:b(2), :z(1)}', 'and an edit of it';
is Reader.m, '[3, 9]', 'a method too';
is loose-read, '[1, 2]', 'the other module has its own';

{
    my %d is default(3);
    sub refill { %d = b => 1; %d<zz> }
    %d = a => 1;
    is %d<zz>, 3, 'an assignment keeps the default';
    is refill, 3, 'also from a sub';
    my Int @i = 1, 2;
    sub reset { @i = Nil; @i.raku }
    is reset, 'Array[Int].new(Int)', 'Nil stores the element type from a sub';
}

done-testing;

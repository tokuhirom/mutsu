use Test;

# `$f = X.new` to a variable a nested sub or a closure captured writes the
# object through the variable's cell, like a number or a string (#23855).

plan 22;

my class Field { has $.text is rw = ''; method add($t) { $!text ~= $t; self } }
my class Other { }
my class ListLike does Iterable { has @.items; method iterator() { @!items.iterator } }
my class Sub is Field { }

sub parse(*@parts) {
    my Field $f = Field.new;
    my @done;
    my sub keep() returns Bool { @done.push($f.text); !($f = Field.new) }
    my @kept;
    for @parts -> $p { $f.add($p); @kept.push(keep()) }
    (@done.join(','), @kept.grep(*.so).elems, $f.text)
}
my @got = parse('a', 'b', 'c');
is @got[0], 'a,b,c', 'each call starts a new object';
is @got[1], 0, 'the assignment is the object, a true value';
is @got[2], '', 'the declaring routine sees the last one';
is parse('x')[0], 'x', 'a second call has a variable of its own';

{
    sub f($v) {
        my Field $f = Field.new;
        my sub set() { ($f = $v).^name }
        set() ~ ' ' ~ $f.^name
    }
    is f(Field.new), 'Field Field', 'a value of the type';
    is f(Sub.new), 'Sub Sub', 'a value of a subclass';
    throws-like { f(Other.new) }, X::TypeCheck::Assignment, 'an object of another class';
    throws-like { f(3) }, X::TypeCheck::Assignment, 'a number';
}

{
    sub f() {
        my $f = 1;
        my sub set() { $f = Field.new(text => 'n'); Nil }
        set();
        my $same = $f;
        $f.add('!');
        $same.text
    }
    is f(), 'n!', 'the variable holds the object itself';
}

{
    my $o = Field.new(text => 'one');
    my &set = -> $n { $o = $n };
    my $two = Field.new(text => 'two');
    ok set($two) === $two, 'a closure assigns and returns the object';
    ok $o === $two, 'the variable has it';
    set(5);
    is $o, 5, 'a number after an object';
    set(Field);
    nok $o.defined, 'a type object';
    set($two);
    is $o.text, 'two', 'and the object again';
}

{
    my $o = 0;
    my &set = -> $n { $o = $n };
    set(ListLike.new(items => [1, 2, 3]));
    my $n = 0;
    $n++ for $o;
    is $n, 1, 'an Iterable object in a scalar is one item';
    my @a = $o;
    is @a.elems, 1, 'also in an array assignment';
}

{
    sub f(Field $f) {
        my sub set() { $f = Field.new }
        set()
    }
    dies-ok { f(Field.new) }, 'a readonly parameter stays readonly';
    sub g(Field $f is copy) {
        my sub set() { $f = Field.new(text => 'copy') }
        set();
        $f.text
    }
    is g(Field.new), 'copy', 'a copy parameter does not';
}

{
    my $o = Field.new(text => 'outer');
    my $alias := $o;
    my &set = { $o = Field.new(text => 'inner') };
    set();
    is $alias.text, 'inner', 'a bound alias follows';
}

{
    my subset Named of Field where { .text ne '' };
    my Named $o = Field.new(text => 'x');
    my &set = -> $n { $o = $n };
    set(Field.new(text => 'y'));
    is $o.text, 'y', 'a subset accepts the object';
    throws-like { set(Field.new) }, X::TypeCheck::Assignment, 'and refuses one';
    is $o.text, 'y', 'which leaves the variable alone';
}

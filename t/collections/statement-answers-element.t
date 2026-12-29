use Test;

# `do`, `try`, `quietly` and a statement in parentheses answer the element or
# the slice that they end in, not a copy of its value.

plan 5;

sub set($x is rw) { $x = 9 }
sub show($x) { $x.defined }

subtest 'as an argument' => {
    my @a = 1, 2, 3, 4;
    set((do @a[0]));
    set((@a[1] if 1));
    set((try @a[2]));
    set(quietly { @a[3] });
    is-deeply @a, [9, 9, 9, 9], 'the element is written';
    my %h;
    nok show((do %h<a>)), 'a key that does not exist';
    is-deeply %h, {}, 'is not created by a read';
    set((do %h<a><b>));
    is-deeply %h, %(a => { b => 9 }), 'and is by a write';
    my Int @t = 1, 2;
    throws-like { -> $x is rw { $x = 'a' }((do @t[0])) }, X::TypeCheck::Assignment,
        'the declared type holds';
}

subtest 'as the topic of a loop' => {
    my @a = 1, 2, 3;
    $_ = 9 for (do @a[0]);
    is-deeply @a, [9, 2, 3], 'an element';
    $_++ for (@a[1, 2] if 1);
    is-deeply @a, [9, 3, 4], 'a slice';
    my %h = a => 1;
    $_ = 5 for (do %h<a b>);
    is-deeply %h, %(a => 5, b => 5), 'a slice of a hash';
    my $x = 1;
    for (quietly { $x }) { $_ = 7 }
    is $x, 7, 'a variable that a `quietly` block answers';
}

subtest 'in a list' => {
    my @a = 1, 2;
    my $l = ((do @a[0]), 5);
    $l[0] = 9;
    is-deeply @a, [9, 2], 'the List holds the container';
    my @copy = (do @a[0]), 5;
    @copy[0] = 0;
    is-deeply @a, [9, 2], 'an Array holds a copy';
    sub first(@p) { @p[0] = 7 }
    first((do @a[0, 1]));
    is-deeply @a, [7, 2], 'a slice passed to an array parameter';
}

subtest '.VAR' => {
    my @a = 1, 2;
    my %h;
    is (do @a[0]).VAR.^name, 'Scalar', 'an element';
    is (do %h<a>).VAR.^name, 'Scalar', 'a key that does not exist';
    is-deeply %h, {}, 'which stays absent';
    is (do Int).VAR.^name, 'Int', 'a type object is no container';
}

subtest 'an element of a List is a value' => {
    my @l := (1, 2);
    throws-like { set((do @l[0])) }, X::Parameter::RW, 'as an argument';
    throws-like { $_ = 9 for (do @l[0]) }, Exception, 'in a loop',
        message => /'immutable value'/;
}

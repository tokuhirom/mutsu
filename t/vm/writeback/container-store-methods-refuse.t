use Test;

# The store and element methods every value answers: which of them change the
# variable, and which refuse (#24627).

plan 9;

subtest 'a value that is no list is its own element 0' => {
    plan 7;
    my $v = 5;
    is $v.ASSIGN-POS(0, 7), 7, 'ASSIGN-POS answers the new value';
    is $v, 7, '... and the variable holds it';
    throws-like { $v.ASSIGN-POS(1, 8) }, X::OutOfRange, 'another index is out of range';
    throws-like { 5.ASSIGN-POS(0, 7) }, X::Assignment::RO, 'a literal is in no container';
    my Int $typed = 5;
    throws-like { $typed.ASSIGN-POS(0, "x") }, X::TypeCheck::Assignment,
        'the type of the variable is checked';
    throws-like { sub ($p) { $p.ASSIGN-POS(0, 1) }(5) }, Exception,
        'a read-only parameter refuses';
    throws-like { (-> $p { $p.push(1) })(Any) }, Exception,
        '... also the undefined one of a block that push would fill';
}

subtest 'a List and a Range hold no containers' => {
    plan 3;
    my $list = (1, 2);
    throws-like { $list.ASSIGN-POS(0, 7) }, X::Assignment::RO, 'List';
    is-deeply $list, (1, 2), '... which is unchanged';
    throws-like { (1..3).ASSIGN-POS(0, 7) }, X::Assignment::RO, 'Range';
}

subtest 'STORE' => {
    plan 5;
    throws-like { 5.STORE(7) }, X::Assignment::RO, message => 'Cannot modify an immutable Int (5)';
    throws-like { Int.STORE(7) }, X::Assignment::RO,
        message => "Cannot modify an immutable 'Int' type object";
    throws-like { (a => 1).STORE(7) }, X::Assignment::RO, 'Pair';
    my %h = a => 1;
    throws-like { %h.STORE(1, 2, 3) }, X::Multi::NoMatch, 'a Hash takes one list or two';
    my @a = 1, 2;
    throws-like { @a.STORE(1, 1) }, X::Multi::NoMatch, 'an Array takes one list';
}

subtest 'the methods of a key' => {
    plan 5;
    throws-like { 5.ASSIGN-KEY("a", 7) }, Exception,
        message => 'Type Int does not support associative indexing.';
    my @a = 1, 2;
    throws-like { @a.ASSIGN-KEY("a", 7) }, Exception,
        message => 'Type Array does not support associative indexing.';
    my %h = a => 1;
    throws-like { %h.ASSIGN-KEY("a") }, X::Multi::NoMatch, 'ASSIGN-KEY without a value';
    throws-like { %h.DELETE-KEY("a", "b") }, X::Multi::NoMatch, 'DELETE-KEY of two keys';
    is-deeply %h, %(a => 1), 'nothing changed';
}

subtest 'several indices' => {
    plan 6;
    is 5.AT-POS(0, 0), 5, 'AT-POS';
    isa-ok 5.AT-POS(0, 1), Failure, 'AT-POS out of range';
    ok 5.EXISTS-POS(0, 0), 'EXISTS-POS';
    nok 5.EXISTS-POS(0, 1), 'EXISTS-POS out of range';
    my @a = [1, 2], [3, 4];
    isa-ok @a.DELETE-POS(0, 1, 0), Failure, 'an Int lets no element go';
    is-deeply @a, [[1, 2], [3, 4]], '... and nothing changed';
}

subtest 'Array.DELETE-POS takes an Int' => {
    plan 5;
    my @a = 1, 2, 3;
    isa-ok @a.DELETE-POS("1"), Failure, 'a Str';
    isa-ok @a.DELETE-POS(1e0), Failure, 'a Num';
    throws-like { @a.DELETE-POS(-1).self }, X::OutOfRange, 'a negative one';
    is-deeply @a, [1, 2, 3], 'nothing is removed';
    is @a.DELETE-POS(2), 3, 'an Int removes';
}

subtest 'Array.grab' => {
    plan 5;
    is [7,].grab, 7, 'of an array in no variable';
    my $a = [1, 2, 3];
    is-deeply $a.grab(*).sort.List, (1, 2, 3), 'every element';
    is-deeply $a, [], '... is gone';
    throws-like { $a.grab(1, 2) }, X::Multi::NoMatch, 'two counts';
    my @shaped[3] = 1, 2, 3;
    throws-like { @shaped.grab(1).eager }, Exception,
        message => 'Cannot splice a fixed dimension array';
}

subtest 'Buf' => {
    plan 5;
    my $b = Buf.new(1, 2);
    isa-ok $b.push("a"), Failure, 'an element of the wrong type';
    is-deeply $b, Buf.new(1, 2), '... is not stored';
    throws-like { $b.pop(1) }, X::Multi::NoMatch, 'pop takes nothing';
    throws-like { $b.reallocate(1.5) }, Exception, 'reallocate takes an Int';
    is $b.elems, 2, 'nothing changed';
}

subtest 'errors name the element type of a container' => {
    plan 3;
    my Str @a;
    throws-like { @a.nosuch }, X::Method::NotFound,
        message => "No such method 'nosuch' for invocant of type 'Array[Str]'";
    my Int %h;
    throws-like { %h.nosuch }, X::Method::NotFound,
        message => "No such method 'nosuch' for invocant of type 'Hash[Int]'";
    throws-like { @a.ASSIGN-KEY("a", 1) }, Exception,
        message => 'Type Array[Str] does not support associative indexing.';
}

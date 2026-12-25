use Test;

# A built-in coerces a count or a position with `.Int`: a Complex without an
# imaginary part and a string that spells a number stand for that number
# (#23961).

plan 7;

my $one = 1+0i;
my $bad = 0+1i;

sub refused(&code, $type, $what) {
    throws-like &code, X::Numeric::Real, message => /"to $type: imaginary part not zero"/, $what;
}

subtest 'a Complex as a subscript' => {
    plan 16;
    my @a = <a b c d>;
    is @a[1+0i], 'b', 'read';
    is @a[$one], 'b', 'read through a variable';
    is <a b c>[$one], 'b', 'read of a List';
    is @a[0, $one], 'a b', 'in a slice';
    @a[$one] = 'x';
    is @a, 'a x c d', 'assignment';
    is @a[$one]:exists, True, ':exists';
    is @a[$one]:delete, 'x', ':delete';
    is Buf.new(1, 2)[$one], 2, 'a Buf';
    my @s[2;2];
    @s[$one;0] = 3;
    is @s[1;0], 3, 'a shaped array';
    refused { @a[$bad] }, 'Int', 'read';
    refused { <a b c>[$bad] }, 'Int', 'read of a List';
    refused { @a[$bad] = 1 }, 'Int', 'assignment';
    refused { @a[0, $bad] }, 'Int', 'slice';
    refused { @a[$bad]:exists }, 'Int', ':exists';
    refused { @a[$bad]:delete }, 'Int', ':delete';
    my %h{Complex};
    %h{$bad} = 1;
    is %h{$bad}, 1, 'a hash key stays a Complex';
}

subtest 'a Complex as the count of a method' => {
    plan 21;
    is 'abc'.substr($one), 'bc', 'substr';
    is 'abc'.substr(0, $one), 'a', 'substr length';
    is 'abc'.chop($one), 'ab', 'chop';
    is (1, 2, 3).head($one), '1', 'head';
    is (1, 2, 3).tail($one), '3', 'tail';
    is (1, 2, 3).skip($one), '2 3', 'skip';
    is (1, 2, 3).rotate($one), '2 3 1', 'rotate';
    is (1, 2, 3).pick($one).elems, 1, 'pick';
    is (1, 2, 3).roll(2+0i).elems, 2, 'roll';
    is 10.base(2+0i), '1010', 'base';
    refused { 'abc'.substr($bad) }, 'Int', 'substr';
    refused { 'abc'.chop($bad) }, 'Int', 'chop';
    refused { 'abc'.indent($bad) }, 'Int', 'indent';
    refused { (1, 2, 3).head($bad) }, 'Int', 'head';
    refused { (1, 2, 3).tail($bad) }, 'Int', 'tail';
    refused { (1, 2, 3).pick($bad) }, 'Int', 'pick';
    refused { (1, 2, 3).roll($bad) }, 'Int', 'roll';
    refused { (1, 2, 3).combinations($bad) }, 'Int', 'combinations';
    refused { 10.base($bad) }, 'Int', 'base';
    refused { 4.roots($bad) }, 'Int', 'roots';
    refused { 3.round($bad) }, 'Real', 'round';
}

subtest 'a Complex as the count of a routine or an operator' => {
    plan 9;
    is substr('abc', $one), 'bc', 'substr';
    is 'a' x 2+0i, 'aa', 'x';
    is (1 xx 2+0i), '1 1', 'xx';
    is ([x] 'a', 2+0i), 'aa', '[x]';
    refused { substr('abc', $bad) }, 'Int', 'substr';
    refused { head($bad, 1, 2) }, 'Int', 'head';
    refused { pick($bad, 1, 2) }, 'Int', 'pick';
    refused { 'a' x $bad }, 'Int', 'x';
    refused { my @l = 1 xx $bad }, 'Num', 'xx';
}

subtest '$*TOLERANCE says which imaginary part is none' => {
    plan 2;
    my $*TOLERANCE = .1;
    is <a b c>[1+.01i], 'b', 'subscript';
    is <a b c>.head(2+.01i), 'a b', 'method';
}

subtest 'a string or a Bool as a count' => {
    plan 14;
    is <a b c>.head('2'), 'a b', 'List.head';
    is <a b c>.head(True), 'a', 'List.head with a Bool';
    is (1 .. 5).head('2'), '1 2', 'Range.head';
    is (1 .. Inf).head('2'), '1 2', 'head of an endless Range';
    is (1, 2, 3).map(* + 1).head('2'), '2 3', 'Seq.head';
    is <a b c>.tail('2'), 'b c', 'tail';
    is <a b c>.skip('2'), 'c', 'skip';
    is <a b c>.pick('2').elems, 2, 'pick';
    is <a b c>.pick('Inf').elems, 3, 'pick with "Inf"';
    is-deeply (1 .. 5).rotor('2' => '1').List, ((1, 2), (4, 5)), 'rotor with a gap';
    is 255.base('16'), 'FF', 'base';
    is 'abc'.substr(True), 'bc', 'substr with a Bool';
    is 'a' x '0x2', 'aa', 'x';
    my @s['2'];
    is @s.shape, '2', 'the shape of an array';
}

subtest 'a string that spells no number' => {
    plan 7;
    throws-like { <a b c>.pick('x') }, X::Str::Numeric, 'pick';
    throws-like { <a b c>.roll('x') }, X::Str::Numeric, 'roll';
    throws-like { <a b c>.combinations('x') }, X::Str::Numeric, 'combinations';
    throws-like { 255.base('x') }, X::Str::Numeric, 'base';
    throws-like { 'abc'.substr('x') }, X::Str::Numeric, 'substr';
    throws-like { 'a' x 'x' }, X::Str::Numeric, 'x';
    throws-like { my @l = 1 xx 'x' }, X::Str::Numeric, 'xx';
}

subtest "a user's own method and routine get the argument as it is" => {
    plan 3;
    my class A { method head($n) { $n } }
    is A.new.head('x'), 'x', 'method';
    is-deeply A.new.head($bad), $bad, 'method with a Complex';
    my sub head($n, $x) { $n }
    is-deeply head($bad, 1), $bad, 'routine';
}

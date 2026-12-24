use v6;
use Test;

# A store to a key of a value that is not Associative, and to an index of one
# that is not Positional.

plan 27;

sub refused(&code, $message, $name) {
    code();
    flunk $name;
    CATCH { default { like .message, $message, $name } }
}

{
    my %h = a => {b => 1};
    refused { %h<a><b><c> = 1 }, /^ 'Type Int does not support associative indexing.'/, 'a key of an Int two levels down';
    is-deeply %h, {a => {b => 1}}, 'the hash is as it was';
    %h<a><n><c> = 1;
    is-deeply %h, {a => {b => 1, n => {c => 1}}}, 'an absent one becomes a hash';
    my @a = [1, 2], (3, 4), 5;
    refused { @a[0]<k> = 1 }, /^ 'Type Array does not support associative indexing.'/, 'a key of an Array in an array';
    refused { @a[1]<k> = 1 }, /^ 'Type List does not support associative indexing.'/, 'a key of a List in an array';
    refused { @a[2]<k> = 1 }, /^ 'Type Int does not support associative indexing.'/, 'a key of an Int in an array';
    is-deeply @a, [[1, 2], (3, 4), 5], 'the array is as it was';
    refused { @a<x> = 1 }, /^ 'Type Array does not support associative indexing.'/, 'a key of an array variable';
    my $a = [1, 2];
    refused { $a<x> = 1 }, /^ 'Type Array does not support associative indexing.'/, 'a key of an Array in a scalar';
}

{
    my enum Letter <A B>;
    my $e = A;
    refused { $e<a> = 1 }, /^ 'Type Letter does not support associative indexing.'/, 'a key of an enum value';
    refused { $e[1] = 1 }, /^ 'Index out of range. Is: 1, should be in 0..0'/, 'index 1 of an enum value';
    is-deeply $e, A, 'the variable is as it was';
    $e[0] = 1;
    is-deeply $e, 1, 'index 0 assigns the variable';
}

{
    my $f = sub { };
    refused { $f<a> = 1 }, /^ 'Type Sub does not support associative indexing.'/, 'a key of a Sub';
    refused { $f[1] = 1 }, /^ 'Index out of range. Is: 1, should be in 0..0'/, 'index 1 of a Sub';
    isa-ok $f, Sub, 'the variable is as it was';
    my $x = Exception.new;
    refused { $x<a> = 1 }, /^ 'Type Exception does not support associative indexing.'/, 'a key of an Exception';
    my @f = $f,;
    refused { @f[0]<a> = 1 }, /^ 'Type Sub does not support associative indexing.'/, 'a key of a Sub in an array';
    isa-ok @f[0], Sub, 'the array is as it was';
}

{
    'abc' ~~ /$<x>=(b)/;
    my $m = $/;
    refused { $m<x> = 3 }, /'immutable Match'/, 'a named capture of a Match';
    refused { $m<none> = 3 }, /^ 'Cannot modify an immutable Nil value'/, 'an absent one';
    refused { $m[4] = 3 }, /^ 'Cannot modify an immutable Nil value'/, 'an absent positional one';
}

{
    my $h = {a => 1};
    refused { $h[1] = 1 }, /^ 'Index out of range. Is: 1, should be in 0..0'/, 'index 1 of a Hash in a scalar';
    is-deeply $h, {a => 1}, 'the variable is as it was';
    $h[0] = 1;
    is-deeply $h, 1, 'index 0 assigns the variable';
    my $s = SetHash.new('a');
    $s[0] = 1;
    is-deeply $s, 1, 'index 0 of a SetHash assigns the variable';
    my %h = a => 1;
    dies-ok { %h[0] = 1 }, 'index 0 of a hash variable is a hash assignment';
}

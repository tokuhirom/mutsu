use Test;

# The parts of X::Adverb, `.raku` of lists of type objects, and the
# interpolation of a hyper zen slice.

plan 17;

sub adverb-error(&code) {
    my $r = try code;
    my $e = $r ~~ Failure ?? $r.exception !! $!;
    $r.so if $r ~~ Failure;
    $e
}

{
    my @a = 1, 2, 3;
    my $e = adverb-error { @a[0]:k:v };
    isa-ok $e, X::Adverb, 'an array element';
    is $e.what, 'element access', 'what';
    is $e.source, '@a', 'source';
    my %h = a => 1;
    $e = adverb-error { %h{'a','b'}:k:v };
    is $e.what, 'slice', 'what of a hash slice';
    is $e.source, '%h', 'source of a hash slice';
}

is [Array[Int]].raku, '[Array[Int],]', 'a parameterized Array type in an array';
is [Hash[Int]].raku, '[Hash[Int],]', 'a parameterized Hash type';
is [array[int]].raku, '[array[int],]', 'a native array type';
is [Int].raku, '[Int]', 'a type that does not iterate';
is [Array[Int], 1].raku, '[Array[Int], 1]', 'with a second element';

{
    my @y = [1, 2], [3, 4];
    is "@y»[]", '1 2 3 4', '»[] is interpolated';
    is "@y>>[]", '1 2 3 4', '>>[] is interpolated';
    is "@y»[0]", '1 3', '»[0], as before';
    is "a@y.com", 'a@y.com', 'an address is text';
}

{
    my $m = "a\"b" ~~ /./;
    ok $m.raku.contains(':orig("a\\"b")'), '.raku of a Match escapes its text';
    throws-like { 'a' ~< 1 }, X::NYI, '~< is not implemented';
    throws-like { 'a' ~> 1 }, X::NYI, '~> is not implemented';
}

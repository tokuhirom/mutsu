use Test;

# Loops, hypers, compound assignments, `temp` and `let` on an attribute write
# the attribute, whichever way it is spelled.

plan 16;

class Bag2 {
    has @.a is rw = 1, 2;
    has %.h is rw = k => 1;
    has $.s is rw = 1;
    has $.l is rw = [1, 2];

    method loop-private  { for @!a { $_++ }; @!a }
    method loop-values   { $_++ for %!h.values; %!h }
    method hyper         { @!a»++; @!a }
    method with-element  { with $!l[0] { $_ = 7 }; $!l }
    method with-accessor { with @.a[0] { $_ = 7 }; @!a }
    method first-block   { first({ $_ = 7 }, @!a); @!a }
    method listed        { .[0] = 7 given ($.s, 2); $!s }
    method captured      { my $c = \($.s); $c[0] = 7; $!s }
    method assign        { @.a = 7, 8; %.h = b => 2; (@!a, %!h) }
    method compound      { @.a ~= "x"; @!a }
    method push-pairs    { %.h ,= (c => 3); %!h }
    method temp-array    { my @seen; { temp @.a = 7; @seen = @!a }; (@seen, @!a) }
    method temp-hash     { my %seen; { temp %.h; %.h<b> = 2; %seen = %!h }; (%seen, %!h) }
    method let-kept      { { let %.h = b => 2; 1 }; %!h }
    method let-restored  { { let %.h = b => 2; Nil }; %!h }
    method pass-element  { sub f(*@p) { @p[0] = 7; @p }; (f(%!h<k>), %!h) }
}

is-deeply Bag2.new.loop-private, [2, 3], 'for @!a { $_++ }';
is-deeply Bag2.new.loop-values, %(k => 2), '$_++ for %!h.values';
is-deeply Bag2.new.hyper, [2, 3], '@!a»++';
is-deeply Bag2.new.with-element, [7, 2], 'with $!l[0] { $_ = 7 }';
is-deeply Bag2.new.with-accessor, [7, 2], 'with @.a[0] { $_ = 7 }';
is-deeply Bag2.new.first-block, [7, 2], 'first({ $_ = 7 }, @!a)';
is Bag2.new.listed, 7, '($.s, 2)[0] = 7';
is Bag2.new.captured, 7, '\($.s)[0] = 7';
is-deeply Bag2.new.assign, ([7, 8], %(b => 2)), '@.a = and %.h =';
is-deeply Bag2.new.compound, ['1 2x'], '@.a ~= "x"';
is-deeply Bag2.new.push-pairs, %(k => 1, c => 3), '%.h ,= (c => 3)';
is-deeply Bag2.new.temp-array, ([7], [1, 2]), 'temp @.a = 7';
is-deeply Bag2.new.temp-hash, (%(k => 1, b => 2), %(k => 1)), 'a bare temp %.h';
is-deeply Bag2.new.let-kept, %(b => 2), 'let %.h keeps the value';
is-deeply Bag2.new.let-restored, %(k => 1), 'let %.h restores the value';
is-deeply Bag2.new.pass-element, ([7], %(k => 1)), 'a slurpy holds a copy of %!h<k>';

use Test;

# `for %h` over a Hash whose values carry no Scalar containers (slurpy
# `*%_`) or over a Map hands out Pairs whose value is the stored value
# itself, so `for .value` iterates a Hash value instead of seeing one item
# (#19814, PURL's `from-identity(..., qualifiers => { ... })`).

plan 9;

sub slurpy-inner(*%_) {
    my @seen;
    for %_ { for .value { @seen.push: .^name } }
    @seen
}
is-deeply slurpy-inner(q => { a => 1 }), ['Pair'],
    'for %_ { for .value } iterates a slurpy Hash value';

sub slurpy-copy(*%_) {
    my @seen;
    for %_ { my $p = $_; for $p.value { @seen.push: .^name } }
    @seen
}
is-deeply slurpy-copy(q => { a => 1 }), ['Pair'],
    'the iteration Pair copied into a variable keeps a bare value';

sub slurpy-collect(*%_) {
    my %q;
    for %_ {
        if .key eq 'q' { for .value { %q{.key} = .value } }
    }
    %q
}
is-deeply slurpy-collect(q => { foo => 'bar', baz => 'qux' }),
    { foo => 'bar', baz => 'qux' }, 'the PURL qualifiers merge loop';

class C { method m(*%_) { my @s; for %_ { for .value { @s.push: .^name } }; @s } }
is-deeply C.m(q => { a => 1 }), ['Pair'], 'a method slurpy behaves the same';

my %m := Map.new((q => { a => 1 }));
my @map-seen;
for %m { for .value { @map-seen.push: .^name } }
is-deeply @map-seen, ['Pair'], 'for over a Map iterates a Hash value';

# A Hash's own elements are Scalar containers: the value stays one item.
my %h = q => { a => 1 };
my @hash-seen;
for %h { for .value { @hash-seen.push: .^name } }
is-deeply @hash-seen, ['Hash'], 'for over a Hash keeps the element itemized';

# ...and the iteration Pair still aliases the live element.
my %live = a => 1;
for %live -> $p { %live{$p.key} = 42; is $p.value, 42, 'Hash iteration Pair reads the live element' }

sub slurpy-keys(*%_) { %_.map(*.key).sort.list }
is-deeply slurpy-keys(a => 1, b => 2), ('a', 'b'), 'slurpy keys are unchanged';

sub slurpy-raku(*%_) { my @r; for %_ { @r.push: .raku }; @r }
is-deeply slurpy-raku(q => { a => 1 }), [':q({:a(1)})'], 'the Pair gists as before';

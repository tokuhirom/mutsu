use Test;

# An omitted `is raw` named parameter of a method binds the value its type
# gives, on the same call path as a method that is given one.

plan 44;

class K { }
class C {
    method typed(Mu :$t is raw) { $t.^name }
    method plain(:$t is raw) { $t.^name }
    method int(Int :$t is raw) { $t.^name }
    method user(K :$t is raw) { $t.^name }
    method smiley(Int:U :$t is raw) { $t.^name }
    method two($x is raw, :$t is raw, :$u) { ($x, $t.defined, $u // 'none').join(' ') }
    method store(:$t is raw) { $t = 5; 'stored' }
    method given-or-not(:$t is raw) { with $t { $t++; 'given' } else { 'omitted' } }
    method required(:$t! is raw) { $t }
    method definite(Int:D :$t is raw) { $t }
}
my $c = C.new;

for 1..3 -> $round {
    is ($c.typed, $c.plain, $c.int, $c.user, $c.smiley).join(' '), 'Mu Any Int K Int', "the types, round $round";
    is $c.two(1), '1 False none', "beside others, round $round";
    is $c.two(1, u => 2), '1 False 2', "another named one is given, round $round";
    dies-ok { $c.store }, "nothing to store into, round $round";
    my $n = 1;
    is ($c.given-or-not, $c.given-or-not(t => $n), $c.given-or-not, $n).join(' '), 'omitted given omitted 2',
        "given and omitted in turn, round $round";
    dies-ok { $c.required }, "a required one, round $round";
    is C.plain, 'Any', "on the type object, round $round";
}

my $outer = 3;
{
    my $t = 'the caller\'s';
    is $c.plain, 'Any', 'a caller\'s variable of the name is not seen';
    is $t, 'the caller\'s', 'nor changed';
}
class D is C { method plain(:$t is raw) { 'D' ~ callsame } }
is D.new.plain, 'DAny', 'callsame';
class E { method m(:$t is raw) { my &f = { $t.^name }; f() } }
is E.new.m, 'Any', 'a closure reads it';
is E.new.m(t => $outer), 'Int', 'and the one given';

# With no container behind it, the parameter is read-only.
sub no-value(:$t is raw) { $t = 5; $t }
sub no-pos($t? is raw) { $t = 5; $t }
sub literal(:$t is raw = 3) { $t = 5; $t }
sub literal-pos($t is raw = 3) { $t = 5; $t }
class S {
    method no-value(:$t is raw) { $t = 5; $t }
    method no-pos($t? is raw) { $t = 5; $t }
    method literal(:$t is raw = 3) { $t = 5; $t }
    method literal-pos($t is raw = 3) { $t = 5; $t }
}
for 1..2 {
    dies-ok { no-value() }, 'a sub, named';
    dies-ok { no-pos() }, 'a sub, positional';
    dies-ok { literal() }, 'a sub, named with a literal default';
    dies-ok { literal-pos() }, 'a sub, positional with a literal default';
    dies-ok { S.no-value }, 'a method, named';
    dies-ok { S.no-pos }, 'a method, positional';
    dies-ok { S.literal }, 'a method, named with a literal default';
    dies-ok { S.literal-pos }, 'a method, positional with a literal default';
}

# A given variable is stored into.
my $m = 1;
is (literal(t => $m), $m).join(' '), '5 5', 'a sub with a literal default, given a variable';
$m = 1;
is (S.literal(t => $m), $m).join(' '), '5 5', 'a method with one';

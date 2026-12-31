use Test;

plan 31;

# `cmp`, `eqv` and the prefixes take an `Any`.
class M is Mu { }
my $o = M.new;
my $mu = Mu.new;

for $o, $mu -> Mu $v {
    my $n = $v.^name;
    throws-like { $v cmp 3 }, X::Multi::NoMatch, "$n cmp 3";
    throws-like { 3 cmp $v }, X::Multi::NoMatch, "3 cmp $n";
    throws-like { $v eqv $v }, X::Multi::NoMatch, "$n eqv $n";
    throws-like { $v before 2 }, X::Multi::NoMatch, "$n before 2";
    throws-like { $v min 2 }, X::Multi::NoMatch, "$n min 2";
    throws-like { $v eq "a" }, X::Multi::NoMatch, "$n eq 'a'";
    throws-like { ~$v }, X::Multi::NoMatch, "~$n", message => /'prefix:<~>'/;
    throws-like { -$v }, X::Multi::NoMatch, "-$n", message => /'prefix:<->'/;
}
throws-like { &infix:<cmp>($o, 1) }, X::Multi::NoMatch, '&infix:<cmp>';
throws-like { &prefix:<->($o) }, X::Multi::NoMatch, '&prefix:<->';
throws-like { (1, $o).sort.elems }, X::Multi::NoMatch, 'sort';
throws-like { (1, $o).max }, X::Multi::NoMatch, 'max';
throws-like { (1, $o) cmp (1, 2) }, X::Multi::NoMatch, 'cmp of lists';
throws-like { (1, $o) eqv (1, $o) }, X::Multi::NoMatch, 'eqv of lists';
throws-like { { a => $o } eqv { a => $o } }, X::Multi::NoMatch, 'eqv of hashes';
nok (1, $o) eqv (2, $o), 'eqv stops at the first difference';
ok M eqv M, 'eqv of the type object';
nok M eqv 1, '... and of another value';
class A { has $.x }
ok A.new(x => [$o]) eqv A.new(x => [$o]), 'eqv looks at attributes as text';

class S is Mu { method Str { "s" } }
is "{S.new}", 's', 'interpolation calls Str';
is S.new ~ "b", 'sb', 'so does infix ~';
throws-like { ~S.new }, X::Multi::NoMatch, 'prefix ~ does not';

# The operator's own candidates do not compete for such an object.
{
    multi infix:<cmp>(M $a, $b) { Less }
    is $o cmp 1, Less, 'a candidate of the program';
}

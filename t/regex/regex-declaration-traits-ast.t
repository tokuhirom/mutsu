use Test;

# `.AST` of a named regex shows the program's own `is` traits, and an EVAL of
# the tree runs them (#23411).

plan 5;

my $traits = q:to/CODE/;
    my @seen;
    multi sub trait_mod:<is>(Regex $r, :$noted!) { @seen.push($r.name => $noted) }
    CODE

my $regex = ($traits ~ 'my regex ra1 is noted { a }; @seen.map({ .key ~ "=" ~ .value }).join(",")').AST;
ok $regex.raku.contains('RakuAST::Name.from-identifier("noted")'), 'a bare trait is in the tree';
is $regex.EVAL, "ra1=True", 'and runs';

my $token = ($traits ~ 'my token tb1 is noted("x") is export { b }; @seen.map({ .key ~ "=" ~ .value }).join(",")').AST;
ok $token.raku.contains('RakuAST::StrLiteral.new("x")'), 'the argument is in the tree';
is $token.EVAL, "tb1=x", 'and is passed';

is ($traits ~ 'my rule rc1 is noted(1 + 2) { c }; @seen.map({ .key ~ "=" ~ .value }).join(",")').AST.EVAL, "rc1=3",
    'a rule with an expression as the argument';

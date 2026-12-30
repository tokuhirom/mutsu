use Test;

# A token is a method of its grammar: a method can override an inherited token
# and the other way round, and `callsame` in either goes on to what it overrides
# (#25591).

plan 35;

my @log;
sub logged(&code) { @log = (); my \result = code(); (@log.join(' '), result) }

grammar Base {
    token TOP { <a> }
    token a { x { @log.push: 'Base.a' } }
    token pair { <key> '=' <value> }
    token key { \w }
    token value { \d }
}

# A method that overrides a token.
{
    grammar ByMethod is Base { method a { @log.push: 'ByMethod.a'; callsame } }
    my ($log, $m) = logged { ByMethod.parse('x') };
    is $log, 'ByMethod.a Base.a', 'the method is called, and goes on to the token';
    is ~$m<a>, 'x', '... whose match is captured';

    grammar Below is ByMethod { }
    is logged({ Below.parse('x') })[0], 'ByMethod.a Base.a', 'from a grammar below';

    grammar Token is ByMethod { token a { x { @log.push: 'Token.a' } } }
    is logged({ Token.parse('x') })[0], 'Token.a', 'a token overrides the method';

    grammar Named is ByMethod { token a { <b=.ByMethod::a> } }
    ($log, $m) = logged { Named.parse('x') };
    is $log, 'ByMethod.a Base.a', 'the method called by its qualified name';
    is ~$m<a><b>, 'x', '... under an alias';
}

{
    grammar Letters is Base { token TOP { <alpha> }; method alpha { @log.push: 'mine'; callsame } }
    my ($log, $m) = logged { Letters.parse('q') };
    is $log, 'mine', 'a method that overrides a built-in rule';
    is ~$m<alpha>, 'q', '... and goes on to it';
}

{
    grammar Qualified is Base { token TOP { <p> }; method p { self.Base::pair }; token value { 7 } }
    my $m = Qualified.parse('k=7');
    is ~$m<p><value>, '7', 'a rule called by its qualified name keeps its captures';
    is ~$m<p><key>, 'k', '... all of them';
    nok Qualified.parse('k=8'), '... and calls the subrules of the grammar it runs in';
}

# `callsame` in the code of a token.
{
    my $got;
    grammar Block is Base { token a { x { @log.push: 'Block.a'; $got = callsame } } }
    my ($log, $m) = logged { Block.parse('x') };
    is $log, 'Block.a Base.a', 'in a block';
    isa-ok $got, Block, '... it answers a match of the grammar';
    is ~$got, 'x', '... of what the overridden token matched';

    grammar Shifted is Base { token TOP { 'pp' <a> }; token a { x { $got = callsame } } }
    Shifted.parse('ppx');
    is ($got.from, $got.to), (2, 3), 'it matches where the token was entered';

    grammar Assertion is Base { token a { <?{ $got = callsame; True }> x } }
    is logged({ Assertion.parse('x') })[0], 'Base.a', 'in an assertion';

    grammar Declaration is Base { token a { :my $c = callsame; x { $got = $c } } }
    is logged({ Declaration.parse('x') })[0], 'Base.a', 'in a declaration';
    is ~$got, 'x', '... whose variable has the match';

    grammar Interpolated is Base { token a { $(callsame().Str) } }
    is ~Interpolated.parse('x'), 'x', 'in an interpolation';

    grammar Argument is Base { token a { <b(callsame.Str)> }; token b($s) { x { $got = $s } } }
    Argument.parse('x');
    is $got, 'x', 'in an argument of a subrule';

    grammar Fails is Base { token a { y { $got = callsame } } }
    ok Fails.parse('y'), 'the overridden token does not match';
    nok $got, '... which the caller sees';
}

{
    my @got;
    grammar Twice is Base { token a { x { @got.push: callsame.defined } { @got.push: callsame.defined } } }
    Twice.parse('x');
    is @got, (True, False), 'an invocation has one dispatcher, whatever block uses it';

    @got = ();
    grammar Each is Base { token TOP { <a>+ }; token a { x { @got.push: callsame.from } } }
    Each.parse('xxx');
    is @got, (0, 1, 2), 'every invocation has its own';

    grammar Alone is Base { token TOP { <b> }; token b { x { @got = callsame } } }
    Alone.parse('x');
    nok @got[0].defined, 'a token that overrides nothing';
}

# Chains.
{
    grammar One is Base { token a { x { @log.push: 'One.a'; callsame } } }
    grammar Two is One { method a { @log.push: 'Two.a'; callsame } }
    grammar Three is Two { token a { x { @log.push: 'Three.a'; callsame } } }
    is logged({ Three.parse('x') })[0], 'Three.a Two.a One.a Base.a', 'tokens and methods alternate';

    grammar Start is Base { token TOP { x { @log.push: 'Start'; callsame } } }
    is logged({ Start.parse('x') })[0], 'Start Base.a', 'the start rule';

    role Mixed { token a { x { @log.push: 'Mixed.a' } } }
    grammar WithRole is Base does Mixed { }
    grammar OverRole is WithRole { token a { x { callsame } } }
    is logged({ OverRole.parse('x') })[0], 'Mixed.a', 'a token of a role';
}

# Arguments.
{
    grammar Args { token TOP { <a(3)> }; token a($n, $m = 5) { x { @log.push: "$n-$m" } } }
    grammar Same is Args { token a($n is copy) { x { $n = 9; callsame } } }
    is logged({ Same.parse('x') })[0], '3-5', 'callsame passes the arguments of the call';
    grammar With is Args { token a($n) { x { callwith($n + 1, 7) } } }
    is logged({ With.parse('x') })[0], '4-7', 'callwith its own';

    grammar NamedArgs { token TOP { <a(3, :k(4))> }; token a($n, :$k) { x { @log.push: "$n$k" } } }
    grammar SameNamed is NamedArgs { token a($n, :$k) { x { callsame } } }
    is logged({ SameNamed.parse('x') })[0], '34', 'a named one too';

    grammar StartArgs { token TOP($n) { x { @log.push: "T$n" } } }
    grammar SameStart is StartArgs { token TOP($n) { x { callsame } } }
    is logged({ SameStart.parse('x', :args(\(4,))) })[0], 'T4', 'those of the start rule';
}

{
    grammar Proto { token TOP { <a> <a> }; proto token a {*}; token a:sym<x> { x { @log.push: 'Px' } }; token a:sym<y> { y } }
    grammar Candidate is Proto { token a:sym<x> { x { @log.push: 'Cx'; callsame } } }
    is logged({ Candidate.parse('yx') })[0], 'Cx Px', 'a candidate of a proto';
    grammar WholeProto is Proto { method a { @log.push: 'all'; callsame } }
    is logged({ WholeProto.parse('yx') })[0], 'all all Px', 'a method over a proto';
}

{
    class Parent { method m { 'Parent.m' } }
    class Child is Parent { method m { my $r = 1; 'x' ~~ / x { $r = try callsame } /; $r } }
    nok Child.new.m.defined, 'a regex that is no rule does not reach the method around it';
}

use v6;
use Test;

# #24766: the value of the last statement of a block whose own value is dropped
# is sunk like that of any other statement.

plan 27;

my @log;
class Sunk { has $.name; method sink { @log.push: $!name } }
sub sunk($name) { Sunk.new(:$name) }
sub walk($n) { return if $n > 3; take $n; (2 * $n, 2 * $n + 1).map: { walk $_ } }
sub log-of(&code) { @log = (); code(); @log.join(',') }

# gather
is (gather { walk 1 }).join(','), '1,2,3', 'gather runs the lazy Seq a tail call answers';
is (gather { sunk 'g' }).elems, 0, 'gather with an object as its tail';
is log-of({ my @a = gather { take 1; sunk 'g' } }), 'g', 'gather sinks its tail';
is log-of({ my $r; my @a = gather { take 1; $r = sunk 'g' } }), '', 'gather leaves an assigned tail alone';
dies-ok { my sub f { fail 'oops' }; my @a = gather { take 1; f() } }, 'gather throws a Failure at its tail';
is (gather { take 5 }).join(','), '5', 'gather with a take as its tail';

# given and its clauses in sink position
is log-of({ given 1 { sunk 'a' }; Nil }), 'a', 'given block';
is log-of({ given 1 { when 1 { sunk 'w' } }; Nil }), 'w', 'when at the end';
is log-of({ given 1 { when 1 { sunk 'w' }; sunk 'after' }; Nil }), 'w', 'when before the end';
is log-of({ given 1 { default { sunk 'd' } }; Nil }), 'd', 'default';
is log-of({ given 1 { given 2 { sunk 'n' } }; Nil }), 'n', 'nested given';
is log-of({ with 1 { sunk 'with' }; Nil }), 'with', 'with';
is log-of({ without Any { sunk 'without' }; Nil }), 'without', 'without';
is log-of({ sunk($_) given 'mod'; Nil }), 'mod', 'statement modifier given';
is log-of({ given 1 { if 1 { sunk 'if' } }; Nil }), 'if', 'if at the end of a given';
is log-of({ my $r = do given 1 { sunk 'v' }; Nil }), '', 'do given keeps its value';
is log-of({ my $r = sunk 'v'; given 1 { $r }; Nil }), '', 'a bare variable is not sunk';

is log-of({ for 1, 2 { when 1 { sunk 'first' }; Nil }; Nil }), 'first', 'when in the body of a loop';
is log-of({ my $r = do given 1 { when 1 { sunk 'v' }; 5 }; Nil }), '', 'a when keeps the value of a do given';
is log-of({ sub f($_) { when 1 { sunk 'v' }; 5 }; my $r = f(1); Nil }), '', 'and that of a routine';

# CATCH
is log-of({ { die 'x'; CATCH { default { sunk 'c' } } }; Nil }), 'c', 'default in a CATCH';

# supply and whenever
is log-of({ react { whenever Supply.from-list(1, 2) { sunk "e$_" } } }), 'e1,e2', 'whenever body';
is log-of({ react { whenever Supply.from-list(1) { LAST { sunk 'last' } } } }), 'last', 'LAST of a whenever';
is log-of({ (supply { emit 1; sunk 's' }).tap; Nil }), 's', 'supply body';
{
    sub nodes($n) { (1..$n).map: { emit $_ } }
    is (supply { nodes 3 }).list.join(','), '1,2,3', 'supply runs the lazy Seq a tail call answers';
}

# values that are wanted
sub tail { given 1 { when 1 { sunk 't' } } }
is log-of({ my $v = tail() }), '', 'the given that ends a routine keeps its value';
is tail().name, 't', 'and answers it';

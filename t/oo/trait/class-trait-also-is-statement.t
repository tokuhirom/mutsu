use Test;

# `also is TRAIT;` in the body of a type applies the trait as its header would
# (#23182).

plan 14;

my @seen;
multi sub trait_mod:<is>(Mu:U $type, :$rec!) { @seen.push: $type.^name => $rec }

class AsClass     { also is rec(1) }
role AsRole       { also is rec("x") }
grammar AsGrammar { also is rec<a b> }
module AsModule   { also is rec(1, 2) }
package AsPackage { also is rec }
role AsHeader is rec(3) { also is rec(4); method m { 5 } }

is-deeply @seen.List, (
    AsClass => 1,
    AsRole => "x",
    AsGrammar => $("a", "b"),
    AsModule => $(1, 2),
    AsPackage => True,
    AsHeader => 3,
    AsHeader => 4,
), 'every kind of package hands the trait to the handler';

# A handler that is no `multi` is one too. `Test` exports a `multi` of its own,
# so the program runs without it.
is run($*EXECUTABLE, '-e', q[
    sub trait_mod:<is>(Mu:U $type, :$lone!) { say $type.^name, $lone }
    role L1 is lone(1) { }
    role L2 is lone { }
    module L3 is lone(3) { }
], :out).out.slurp(:close), "L11\nL2True\nL33\n", 'a lone `sub trait_mod:<is>` handles roles and modules';

class UsesHeader does AsHeader { }
is UsesHeader.m, 5, 'a role with an applied trait still composes';

grammar RwHeader is rw { has $.a }
my $header = RwHeader.new(a => 1);
$header.a = 2;
is $header.a, 2, '`is rw` on a grammar makes its attributes writable';

grammar RwAlso { also is rw; has $.a }
my $also = RwAlso.new(a => 1);
$also.a = 3;
is $also.a, 3, '`also is rw` in a grammar does too';

my $anon = grammar { also is rw; has $.a }.new(a => 1);
$anon.a = 4;
is $anon.a, 4, '... and in an anonymous one';

# The tree keeps the statement where the source has it: in the body.
sub also-count($source) { +$source.AST.gist.comb('Statement::Also') }
is also-count('class T1 { also is rw; also is hidden; also is Int; }'), 3, 'class';
is also-count('role T2 { also is rw; also is Int; }'), 2, 'role';
is also-count('grammar T3 { also is hidden; }'), 1, 'grammar';

my $tree = 'class T4 { also is DEPRECATED("x"); }'.AST.gist;
ok $tree.contains('Statement::Also') && $tree.contains('DEPRECATED'),
    'a trait with an argument';

is Q[class T5 { also is rw; has $.a }; my $x = T5.new(a => 1); $x.a = 6; $x.a].AST.EVAL, 6,
    'the tree runs as the source does (class)';
is Q[role T6 { also is rw; has $.a }; class T7 does T6 { }; my $x = T7.new(a => 1); $x.a = 7; $x.a].AST.EVAL, 7,
    'the tree runs as the source does (role)';

# A declaration's `will complain` has its place among the traits.
my $will = 'use experimental :will-complain; class T8 is Int will complain { 1 } does Real { }'.AST.gist;
ok $will ~~ / 'Trait::Is' .* 'Trait::Will' .* 'Trait::Does' /, '`will complain` on a class';

# `[ff]` is a reduction with a flip-flop; rakudo has nothing to run it with.
ok '[ff] 1, 2'.AST.gist ~~ / 'Term::Reduce' .* 'FlipFlop.new("ff")' /, '[ff] is read as a reduction';

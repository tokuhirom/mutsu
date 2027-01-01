use Test;
use lib $*PROGRAM.parent(3).add('lib');

# The body of a class, a role or a package that loads a module sees the
# variables it imports, not the ones of the same names around it (#26147).

plan 30;

my $n = "prog";
my @a = 9;
my %h = z => 9;

class Steps {
    use BodyImportedVars;
    method inc { $n++; $n }
    method set { $n = 5; peek() }
    method add { $n += 3; peek() }
    method read { $n }
    method push { @a.push(5); peek() }
    method list { @a = 7, 8; peek() }
    method elem { @a[0] = 6; peek() }
    method key { %h<k> = 7; peek() }
    method hash { %h = k => 8; peek() }
    method block { -> { $n++ }(); peek() }
    method bound { my $r := $n; $r = 6; peek() }
    method own { my $n = 3; $n++; $n }
    method evaled { EVAL q{$n++; $n} }
    method several { ($n, my $z) = 4, 5; peek() }
    method lent { sub i($x is rw) { $x = 8 }; i($n); peek() }
    method for-now { temp $n = 4; peek() }
    method after { again(); }
    our sub routine { $n++; $n }
}

sub step($method, $expected) {
    is Steps."$method"(), $expected, "method $method";
    Steps.after;
}
step 'inc', 2;
step 'set', '5 1 2 1';
step 'add', '4 1 2 1';
step 'read', 1;
step 'push', '1 1 2 5 1';
step 'list', '1 7 8 1';
step 'elem', '1 6 2 1';
step 'key', '1 1 2 7';
step 'hash', '1 1 2 8';
step 'block', '2 1 2 1';
step 'bound', '6 1 2 1';
step 'own', 4;
step 'evaled', 2;
step 'several', '4 1 2 1';
step 'lent', '8 1 2 1';
step 'for-now', '4 1 2 1';
is Steps::routine(), 2, 'an our sub of the class';
Steps.after;

class Runs { use BodyImportedVars; $n++; method read { $n } }
is Runs.read, 2, 'a statement of the class body';
Steps.after;

class Attribute { use BodyImportedVars; has $.x = $n++ }
is Attribute.new.x, 1, 'the default of an attribute';
is Steps.read, 2, '... which changes the imported variable';
Steps.after;

module Mod { use BodyImportedVars; our sub inc { $n++; peek() } }
is Mod::inc(), '2 1 2 1', 'a module';
Steps.after;

role Plain { use BodyImportedVars; method inc { $n++; peek() } }
class DoesPlain does Plain { }
is DoesPlain.inc, '2 1 2 1', 'a role';
Steps.after;

role Typed[::T] { use BodyImportedVars; method inc { $n++; T.^name ~ peek() } }
class DoesTyped does Typed[Int] { }
is DoesTyped.inc, 'Int2 1 2 1', 'a role with a type parameter';
is Typed[Str].new.inc, 'Str3 1 2 1', '... and its pun';
Steps.after;

class Inner { { use BodyImportedVars; method inc { $n++; $n } } }
is Inner.inc, 2, 'a block of a class body';
Steps.after;

sub around {
    my $n = "routine";
    class InRoutine { use BodyImportedVars; method inc { $n++; peek() } }
    InRoutine.inc ~ $n
}
is around(), '2 1 2 1routine', 'a class of a routine';
Steps.after;

{
    use BodyImportedVars;
    $n ~= "x";
    is peek(), '1x 1 2 1', 'a plain block and the routines of the module';
}
Steps.after;

is $n, 'prog', 'the scalar of the program is its own';
is @a, (9,), '... the array too';
is %h, { z => 9 }, '... and the hash';

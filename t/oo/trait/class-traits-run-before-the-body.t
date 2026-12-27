use Test;

# Rakudo applies the traits of a type's header, then compiles its body: a
# `BEGIN` of the body and the traits of its members see what they did (#23411).

BEGIN plan 19;

my @log;
BEGIN @log = ();
multi trait_mod:<is>(Mu:U $type, :$noted!) { @log.push: $noted ~~ Bool ?? 'trait' !! $noted }

role Table {
    has $.table is rw;
    method table-of(Mu) { $!table }
}
multi trait_mod:<is>(Mu:U $type, :$table!) {
    $type.HOW does Table;
    $type.HOW.table = $table;
}
my %columns;
BEGIN %columns = ();
multi trait_mod:<is>(Attribute $attribute, :$column!) {
    %columns{$attribute.name} = $attribute.package.HOW.?table;
}

sub logged() { my @seen = @log; @log = (); @seen.join(' ') }

class Person is table('people') { has $.name is column }
is %columns<$!name>, 'people', "an attribute's trait sees what the class's did";

class InHeader is noted { BEGIN @log.push: 'body' }
BEGIN is logged(), 'trait body', 'a header trait runs before a BEGIN of the body';

class Value is noted { my $x = BEGIN { @log.push: 'body'; 1 }; method x { $x } }
BEGIN is logged(), 'trait body', 'so does it before a BEGIN with a value';
is Value.x, 1, 'which the variable gets';

class Default is noted { has $.x = BEGIN { @log.push: 'body'; 2 } }
BEGIN is logged(), 'trait body', "and before one in an attribute's default";
is Default.new.x, 2, 'which the attribute gets';

my $unit = 3;
class Bound is noted { my $x := BEGIN { $unit }; method up { $x++ } }
BEGIN logged();
$unit = 5;
Bound.up;
is $unit, 6, 'a variable bound to a BEGIN is the variable the BEGIN ends with';

class Also { BEGIN @log.push: 'a'; also is noted; BEGIN @log.push: 'b' }
BEGIN is logged(), 'a trait b', '`also is` runs at its place in the body';

class Args { BEGIN @log.push: 'a'; also is noted('arg'); BEGIN @log.push: 'b' }
BEGIN is logged(), 'a arg b', 'also with an argument';

class Twice is noted { BEGIN @log.push: 'a'; also is noted }
BEGIN is logged(), 'trait a trait', 'a trait of the header and of the body runs twice';

role InRole is noted { my $x = BEGIN { @log.push: 'body'; 4 }; method x { $x } }
BEGIN is logged(), 'trait body', "a role's trait runs before its body";
is InRole.new.x, 4, 'and the body has the value';

grammar InGrammar is noted { BEGIN @log.push: 'body'; token TOP { a } }
BEGIN is logged(), 'trait body', "a grammar's does";

module InModule is noted { my $x = BEGIN { @log.push: 'body'; 5 }; our sub x { $x } }
BEGIN is logged(), 'trait body', "a module's does";
is InModule::x(), 5, 'and its body has the value';

class Outer is noted('outer') { class Inner is noted('inner') { BEGIN @log.push: 'body' } }
BEGIN is logged(), 'outer inner body', 'an outer class has its traits before an inner one';

class Members { method early { 1 }; also is noted; method late { 2 } }
BEGIN logged();
is Members.early + Members.late, 3, 'the members around an `also is` all stand';

sub output($code) {
    my $out = run($*EXECUTABLE, '-e',
        'multi trait_mod:<is>(Mu:U $c, :$rec!) { print "rec " }; ' ~ $code, :out, :!err);
    $out.out.slurp(:close)
}
is output('unit class C is rec; BEGIN print "body"'), 'rec body', 'a `unit class` too';
is output('unit class C; BEGIN print "a "; also is rec; BEGIN print "b"'), 'a rec b',
    'and `also is` in one';

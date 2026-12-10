use Test;

# A lexical class (`my class D does R`) that does a role whose body holds
# statements composes at parse time, under its declaration-site key, as an
# `our` one does; so does a class doing a role whose body binds an outer
# lexical (`my $w := $z`). The compose runs the role body at the class's
# closing `}`, over the unit's lexicals, and holds no later BEGIN in the
# prologue (#20911, ADR-20414). Every expectation is what rakudo prints.

plan 11;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my @l; role R { @l.push(1) }; my class D does R { }; BEGIN say "early"; 1 +;',
        "early\n", 'a BEGIN after a lexical class doing a role with a body',
    'my $z = 1; role R { my $w := $z; $w = 2 }; class C does R { }; BEGIN say "early"; 1 +;',
        "early\n", 'a BEGIN after a class doing a role whose body binds',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

my @log;
@log.push("start");
role R { @log.push("body"); method m { 1 } }
my class B { method b { 'b' } }
my class D is B does R { }
my $seen;
BEGIN $seen = D.^name ~ ':' ~ @log.join(',');
sub f { my class E does R { method e { 'e' } }; E.new.e ~ E.new.m }
is $seen, 'D:body', 'a later BEGIN sees the lexical class and the body it ran';
is-deeply @log, ['body', 'body', 'body', 'start'], 'each compose ran the body once, before the mainline';
is D.new.m ~ D.new.b, '1b', 'the lexical class has the role method and its parent';
is f() ~ f(), 'e1e1', 'a lexical class of a routine composes too';
{
    my class D does R { method x { 'inner' } }
    is D.new.x, 'inner', 'an inner lexical class of the same name is its own';
}
is D.^name, 'D', 'the outer one is unchanged';

# A role body binding an outer lexical aliases the unit's own container.
my $z = 5;
my @a = 1, 2;
role Alias { my $w := $z; my @b := @a; method get { "$w @b[]" } }
class C does Alias { }
my class L does Alias { }
$z = 9;
@a.push(3);
is C.new.get, '9 1 2 3', 'the bound names alias the unit containers';
is L.new.get, '9 1 2 3', 'for a lexical class too';
my $name;
BEGIN $name = C.^name;
is $name, 'C', 'a later BEGIN reaches the composed class';

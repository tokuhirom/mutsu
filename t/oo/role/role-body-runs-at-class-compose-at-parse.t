use Test;

# A role whose body holds statements, and a class that does it, compose at
# parse time: the class's compose runs the role body once, at the class's
# closing `}`, over the unit's lexicals in their static state, as rakudo does.
# Neither holds a later BEGIN in the prologue (#20911, ADR-20414). Every
# expectation is what rakudo prints.

plan 12;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'my @l; role R { @l.push(1) }; class A does R { }; BEGIN say "early"; 1 +;',
        "early\n", 'a BEGIN after a class doing a role with a body',
    'my @l; role R { @l.push(1) }; BEGIN say "early"; 1 +;',
        "early\n", 'a BEGIN after a role with a body',
    'my $n = 0; role R { $n++ }; sub f { class B does R { } }; BEGIN say "early"; 1 +;',
        "early\n", 'a BEGIN after a class of a routine doing such a role',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

# The body ran once per composing class, before the mainline, against the
# unit's own containers.
my @log;
@log.push("start");
role R { @log.push("body"); method m { 1 } }
class A does R { }
class B is A does R { has $.x }
my $seen;
BEGIN $seen = @log.join(',');
@log.push("end");
is $seen, 'body,body', 'a later BEGIN sees what the compose left';
is-deeply @log, ["body", "body", "start", "end"], 'the mainline writes the same array';
is A.new.m + B.new.m, 2, 'the composed methods work';

# A scalar the body bumps, and a class in a routine that never runs.
my $count;
role Counted { $count++; method c { 'c' } }
sub never-called { class InSub does Counted { } }
is $count, 1, 'a class in an uncalled routine ran the body once at compile time';
is InSub.c, 'c', 'and is composed';

# A run-time composition (a mixin) runs the body the unit compiled, against
# the declaration site's variable, not the composer's.
my $mixed = 'decl';
role Mixy { $mixed ~= '+'; method mm { 'mm' } }
sub composer($n) { my $mixed = 'composer'; my $o = $n but Mixy; $mixed }
is composer(1), 'composer', "the composer's own variable is left alone";
is $mixed, 'decl+', 'the mixin wrote the declaration-site variable';

# A role that does another runs both bodies, its own first.
my @order;
role Outer { @order.push: "Outer" }
role Inner does Outer { @order.push: "Inner" }
class L does Inner { }
is @order.join(','), 'Inner,Outer', 'both bodies ran, in rakudo order';
ok L ~~ Outer, 'the class does the outer role';

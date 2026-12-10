use Test;

# A parametric role (`role R[$x]`) composes at parse time, and so does a class
# that does it with arguments reaching nothing of the unit (`does R[1]`,
# `does C[{ $^n * 2 }]`), as rakudo composes both when they close. A later
# BEGIN then runs at parse time. Only a role family's first candidate composes
# at parse time, and no class composes against a family of several. Every
# expectation is what rakudo prints (#20911, ADR-20414).

plan 11;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    (exitcode => $proc.exitcode, out => $proc.out.slurp(:close), err => $proc.err.slurp(:close))
}

# A syntax error after the BEGIN: its output precedes the error only if it ran
# at parse time.
for (
    'role R[$x] { method m { $x } }; class A does R[1] { }; BEGIN say A.new.m; 1 +;',
        "1\n", 'a BEGIN after a class doing a parametric role',
    'role C[&f] { method c(|a) { f(|a) } }; class G does C[{ $^n * 2 }] { }; BEGIN say G.new.c(21); 1 +;',
        "42\n", 'a BEGIN after a class doing a role with a placeholder block',
) -> $code, $out, $what {
    my %r = run-code $code;
    is %r<out>, $out, "$what: runs at parse time";
}

role R[$x] { method m { "one $x" } }
class A does R[1] { }
role T[::T] { method t { T.^name } }
role D[$x = 5] { method d { $x } }
class E does T[Str] does D { }
class F does D[7] { }
role C[&f] { method c(|a) { f(|a) } }
class G does C[{ $^n * 2 }] { }
my $seen;
BEGIN $seen = (A.new.m, E.new.t, E.new.d, F.new.d, G.new.c(21)).join('|');
is $seen, 'one 1|Str|5|7|42', 'a BEGIN sees the classes composed at parse time';
is A.new.m, 'one 1', 'the class keeps the candidate it composed';
is G.new.c(4), 8, 'the block argument works at run time';

# A later candidate joins the family: the class composed against the first
# keeps it, and one against the family takes the candidate it names.
role R[$x, $y] { method m { "two $x $y" } }
class B does R[1, 2] { }
is A.new.m, 'one 1', 'an earlier class keeps the first candidate';
is B.new.m, 'two 1 2', 'a later class takes the candidate its arguments select';
is R.^candidates.elems, 2, 'both candidates are in the family';

# A plain role beside a parametric one keeps its own methods.
role Group[Int $n] { method kind { 'param' } }
role Group { method kind { 'plain' } }
class Plain does Group { }
class Param does Group[2] { }
is Plain.new.kind, 'plain', 'the plain candidate keeps its method';
is Param.new.kind, 'param', 'the parametric candidate keeps its own';

# An argument reaching a unit variable reads it at the class's compose.
my $v = 3;
role V[$x] { method v { $x // 'undef' } }
class H does V[$v] { }
is H.new.v, 'undef', 'the argument is read when the class composes';

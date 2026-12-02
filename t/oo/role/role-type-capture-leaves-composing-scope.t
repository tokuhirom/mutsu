use Test;

# Composing a parametric role binds its type capture (`::T`) for the role
# body, and that binding stays the role's: the composing scope does not see
# it afterwards (#19980). It used to be left there, so after `P[Int]` a later
# `role T` of the same scope resolved `T` as `Int`.

plan 8;

role P[::T] { sub helper() { T.^name }; method m { helper() }; method t { T.^name } }

is P[Int].new.m, 'Int', "the role body's sub sees the capture";
is P[Int].new.t, 'Int', '... and so does its method';
ok ::('T') ~~ Failure, 'the capture is not bound in the composing scope afterwards';

is P[Str].new.t, 'Str', 'another parameterization sees its own';
is P[Int].new.t, 'Int', '... and the first keeps its own';
is P[Int].new.m, 'Int', "... in the role body's sub too";

class C does P[Rat] { }
is C.new.t, 'Rat', 'a class composing the role sees its capture';

# The reported shape, in a program of its own: a role named `T` declared
# after `Q[Int]` ran a wrapped sub of its body.
my $program = q:to/END/;
    multi sub trait_mod:<is>(Routine $r, :$probe!) { $r.wrap(-> |c { 1 }) }
    role Q[::T] { sub qp() is probe(1) { }; method m { qp() } }
    Q[Int].new.m;
    multi sub trait_mod:<is>(Method $r, :$tag!) { $r.wrap(-> |c { "<" ~ callsame() ~ ">" }) }
    role T { has $.x = 5; method mt() is tag { "x=$!x" } }
    print T.new.mt;
    END
my $proc = run $*EXECUTABLE, '-e', $program, :out, :err;
is $proc.out.slurp(:close), '<x=5>', 'a later role named T is that role' or diag $proc.err.slurp(:close);

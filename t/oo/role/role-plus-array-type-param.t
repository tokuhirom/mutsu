use Test;

# A one-arg-rule slurpy role parameter (`role R[+@set]`) takes any number of
# arguments, like `*@set` (ProblemSolver's `ProblemSolver::Domain[1, 2, 3]`).

plan 5;

role R[+@set] { method pos { @set.List } }

is-deeply R[1, 2, 3].new.pos, (1, 2, 3), 'several arguments';
is-deeply R[1].new.pos, (1,), 'one argument';
is-deeply R[(1, 2)].new.pos, (1, 2), 'one list argument is flattened';

role S[+@set] does Associative { method elems { @set.elems } }
is S[4, 5, 6].new.elems, 3, 'with a does clause';

role T[$x] { method x { $x } }
throws-like { T[1, 2].new }, X::Role::Parametric::NoSuchCandidate,
    'a plain parameter still refuses extra arguments';

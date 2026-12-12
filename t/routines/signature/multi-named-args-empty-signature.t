use Test;

plan 7;

class Solver {
    multi method solve(:$now where *.so, |rest) { self.solve(|rest) }
    multi method solve(Int $n, *% ()) { $n }
}

is Solver.solve(:now, 42), 42, 'capture candidate can consume the control argument';
is Solver.solve(43), 43, 'empty named slurpy accepts a positional-only call';

multi sub select(Int $n, :$valid, *% ()) { 'specific' }
multi sub select(|) { 'fallback' }

is select(1, :valid), 'specific', 'explicit named argument is consumed';
is select(1, :valid, :extra), 'fallback', 'surplus named argument excludes the candidate';
is select(1, :extra), 'fallback', 'only surplus named arguments excludes the candidate';

role DefaultSolver {
    multi method run(Int $n, |rest) { 'positional' }
}

class CustomSolver does DefaultSolver {
    multi method run(:$show where *.so, |rest) { 'named' }
}

is CustomSolver.new.run(1, :show), 'named', 'direct candidate is declared before composed candidate';
is CustomSolver.new.run(1), 'positional', 'composed candidate remains applicable';

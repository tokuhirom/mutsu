# A grammar parse remembers its LTM rankings

Backtracking in a grammar often calls the same proto, or reaches the same `|`, at a position
where it already ranked the candidates. Each such ranking ran the LTM automaton again. An rx run
now keeps the rankings it measured, by automaton and position, for automata whose run reads
nothing but the subject and the token definitions. On Anton's Armenian benchmark nine in ten
automaton runs were such repeats; the benchmark proxy runs 9.2% fewer instructions.

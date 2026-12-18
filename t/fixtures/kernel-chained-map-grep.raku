# Chained `.grep` / `.map` callbacks pulled lazily, a chunk at a time: each
# closed integer callback may run as a native kernel, and an element the
# kernel declines (a big Int, an overflow, a non-Int) takes the body.
say (1 .. 200_000).grep(* %% 3).map(* + 1).sum;
say (1 .. 50_000).map(* * 7).grep(* % 5 == 1).map(* - 2).elems;
say ((9223372036854775000 .. 9223372036854775900).map(* + 500).grep(* %% 2).tail);
say (|(1 .. 2000), 2.5, 'x' x 0, 3).grep({ $_ ~~ Int && $_ %% 4 }).map(* div 2).sum;

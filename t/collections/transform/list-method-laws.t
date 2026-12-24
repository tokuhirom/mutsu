use Test;

# List methods and object hashes: laws from RakuLaws (#23516).

plan 16;

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R (<1e3>, <90e1>, <9e2>).max.raku; R max(<1e3>, <90e1>).raku; R (<1e3>, <90e1>, 7e2).sort.raku;
    is @said.join('|'), 'NumStr.new(1000e0, "1e3")|NumStr.new(1000e0, "1e3")|(700e0, NumStr.new(900e0, "90e1"), NumStr.new(1000e0, "1e3")).Seq',
        'say (<1e3>, <90e1>, <9e2>).max.raku; say max(<1e3>, <90e1>).raku; say (<1e3>, <90e1>, 7...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R (<1e3>, "90e1").max.raku; R (<9e2>, <90e1>).max.raku;
    is @said.join('|'), '"90e1"|NumStr.new(900e0, "9e2")',
        'say (<1e3>, "90e1").max.raku; say (<9e2>, <90e1>).max.raku';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R sort(-10); R sort("a").raku; R sort(%(b => 1, a => 2)).raku; R sort($(3, 1)).raku;
    is @said.join('|'), '(-10)|("a",).Seq|(:a(2), :b(1)).Seq|(1, 3).Seq',
        'say sort(-10); say sort("a").raku; say sort(%(b => 1, a => 2)).raku; say sort($(3, 1))....';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R (1..3).rotor(0 => 1, 1); R (1..5).rotor(2, 0 => 1); R ().rotor(0, 1); R (1..4).rotor(0, 1 => 1);
    is @said.join('|'), '(() (1) () (2) () (3) ())|((1 2) () (3 4) ())|(())|(() (1) () (3) ())',
        'say (1..3).rotor(0 => 1, 1); say (1..5).rotor(2, 0 => 1); say ().rotor(0, 1); say (1..4...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R (1..5).rotor(2 => -1, 0 => 2, :partial); R (1..3).rotor(3, 0); R (1..3).rotor(*, 0);
    is @said.join('|'), '((1 2) () (2 3) () (3 4) () (4 5) () (5))|((1 2 3) ())|((1 2 3))',
        'say (1..5).rotor(2 => -1, 0 => 2, :partial); say (1..3).rotor(3, 0); say (1..3).rotor(*...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    try (1..3).rotor(0).sink; R $!.message;
    is @said.join('|'), 'Batching sublist length is out of range. Is: 0, should be in 1..^Inf',
        'try (1..3).rotor(0).sink; say $!.message';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    try (1..3).rotor(2 => -3).eager; R $!.message.lines.elems, $!.message.lines[0];
    is @said.join('|'), '2Rotorizing gap is out of range. Is: -3, should be in -2..^Inf; ',
        'try (1..3).rotor(2 => -3).eager; say $!.message.lines.elems, $!.message.lines[0]';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    try (1..3).rotor(-1, 2).eager; R $!.message.lines[0];
    is @said.join('|'), 'Rotorizing sublist length is out of range. Is: -1, should be in 0..^Inf; ',
        'try (1..3).rotor(-1, 2).eager; say $!.message.lines[0]';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R [[1,2],3].deepmap({ $_ > 1 ?? $_ !! Empty }); R (1,(2,3)).deepmap({ Empty }).raku; R [1,[2,3]].deepmap({ slip(1,2) }).raku;
    is @said.join('|'), '[[2] 3]|($( ),)|[1, 2, [1, 2, 1, 2]]',
        'say [[1,2],3].deepmap({ $_ > 1 ?? $_ !! Empty }); say (1,(2,3)).deepmap({ Empty }).raku...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R [[1,2],3].duckmap(-> Int $x { $x > 1 ?? $x !! Empty }).raku; R [1,2,3].nodemap({ $_ > 1 ?? $_ !! Empty }).raku;
    is @said.join('|'), '[[2], 3]|(Empty, 2, 3)',
        'say [[1,2],3].duckmap(-> Int $x { $x > 1 ?? $x !! Empty }).raku; say [1,2,3].nodemap({ ...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R (1..6).hyper.grep(* %% 2, :k).list; R (1..6).hyper.grep(* %% 2, :kv).list; R (1..6).race.grep(* %% 2, :p).list.sort;
    is @said.join('|'), '(1 3 5)|(1 2 3 4 5 6)|(1 => 2 3 => 4 5 => 6)',
        'say (1..6).hyper.grep(* %% 2, :k).list; say (1..6).hyper.grep(* %% 2, :kv).list; say (1...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %h{Any} = (1 => 2, 2.0 => 3, 2 => 4); R %h.elems; %h = 1.0 => 5, 1 => 6, "1" => 7; R %h.elems; my %c{Any} = %h; R %c.elems; my %p = %h; R %p.elems;
    is @said.join('|'), '3|3|3|1',
        'my %h{Any} = (1 => 2, 2.0 => 3, 2 => 4); say %h.elems; %h = 1.0 => 5, 1 => 6, "1" => 7;...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    state %h{Any} = 1 => 2, 1.0 => 3; R %h.elems;
    is @said.join('|'), '2',
        'state %h{Any} = 1 => 2, 1.0 => 3; say %h.elems';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    my %g; try %g.classify-list({ 1 }, 1..*); R $!.message; try %g.categorize-list({ 1 }, 1..*); R $!.message; R $!.^name;
    is @said.join('|'), 'Cannot classify a lazy list onto a Hash|Cannot .categorize a lazy list onto a Hash|X::Cannot::Lazy',
        'my %g; try %g.classify-list({ 1 }, 1..*); say $!.message; try %g.categorize-list({ 1 },...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R <a>.Bag.fmt.raku; R <a>.Set.fmt.raku; R <a>.Mix.fmt.raku; R <a b>.Bag.fmt.lines.elems;
    is @said.join('|'), '"a\\t1"|"a\\tTrue"|"a\\t1"|2',
        'say <a>.Bag.fmt.raku; say <a>.Set.fmt.raku; say <a>.Mix.fmt.raku; say <a b>.Bag.fmt.lin...';
}

{
    my @said; my sub R(**@v) { @said.push(@v.map(*.gist).join) }
    R (quietly FatRat.Real.^name);
    is @said.join('|'), 'FatRat',
        'say (quietly FatRat.Real.^name)';
}

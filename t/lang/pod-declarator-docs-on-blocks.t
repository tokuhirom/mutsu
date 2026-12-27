use Test;

# A bare block, a pointy block and the block of a statement are declarands
# too: `#|` and `#=` document them (#25080).

sub output(Str:D $code) {
    my $proc = run($*EXECUTABLE, '-e', $code, :out, :err);
    $proc.out.slurp(:close);
}
sub warnings(Str:D $code) {
    my $proc = run($*EXECUTABLE, '-e', $code, :out, :err);
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}
sub documented(Str:D $code) {
    output("$code\nprint \$=pod.map(\{ .WHEREFORE.^name ~ ':' ~ .contents.join }).join('|')")
}

plan 18;

is documented("#| a\n\{ my \$x = 1 }"), 'Block:a', '#| before a bare block';
is documented("\{ my \$x = 1 } #= a"), 'Block:a', '#= behind a bare block';
is documented("#| a\nif 1 \{ my \$x = 1 }"), 'Block:a', '#| before an if';
is documented("#| a\nfor ^1 -> \$i \{ }"), 'Block:a', '#| before a for with a pointy block';
is documented("my \$x = \{ 2 }; #= a"), 'Block:a', '#= behind a block on the right of an assignment';
is documented("#| a\nsub f(\$x) \{ my \$y = -> \$z \{ } }"), 'Sub:a', 'a sub before the block in it';

# A subset is declared where its condition starts, an enum at its end.
is documented("subset S of Int where \{ #= a\n 1 };"), 'S:a', '#= inside the condition of a subset';
is documented("subset S of Int where 1 #= a\n;"), 'S:a', '#= behind the condition of a subset';
is documented("subset S of Int #= a\nwhere 1;"), '', '#= before the condition of a subset';
is documented("enum E #= a\n<a b>;"), '', '#= before the values of an enum';

# The warning about a comment without a declarand shows its source line.
like warnings("say 3;\nsay 4; #= a"),
    /'Missing declarand for trailing declarator doc' \N* \n \N* ':2' \n \s+ '------> say 4; #= a' .* '<EOL>'/,
    'a trailing comment: the place behind it';
like warnings("say 3;\n#| a\nsay 4;"),
    /'Missing declarand for leading declarator doc' \N* \n \N* ':1' \n \s+ '------> ' .* 'say 3;'/,
    'a leading comment: the head of the unit';
is warnings("#| a\n\{ my \$x = 1 }"), '', 'no warning for a block';

class A {
    submethod BUILD { } #= doc
    method m { }
}
is A.^submethod_table<BUILD>.WHY.Str, 'doc', '.^submethod_table answers the submethod itself';
isa-ok A.^submethod_table<BUILD>, Submethod, 'which is a Submethod';

is warnings("subset S of Int #= b\n where \{ 1 }; #= a").comb('Missing').elems, 1,
    'one of two comments of a subset has no declarand';
is documented("subset S of Int #= b\n where \{ 1 }; #= a"), 'S:a', 'and the other documents it';
is documented("proto f(|) \{*} #= a"), 'Sub:a', 'the body of a proto is no block of its own';

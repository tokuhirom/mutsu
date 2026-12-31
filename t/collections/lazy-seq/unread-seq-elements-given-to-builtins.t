use Test;

# An array can hold the result of a .map that nothing has read yet. A built-in
# that takes the text or the elements of such an array reads the .map first.

plan 44;

sub fresh() { my @a = 1, 2, 3; [@a.map({ $_ * 2 }), 1] }

my $file = $*TMPDIR.add("mutsu-unread-seq-{$*PID}-{1e9.rand.Int}");
END { .unlink with $file }

# Files
{
    my @x = fresh; $file.spurt(@x);
    is $file.slurp, "2 4 6 1", 'IO::Path.spurt';
    @x = fresh; $file.spurt(@x, :append);
    is $file.slurp, "2 4 6 12 4 6 1", 'IO::Path.spurt(:append)';
    @x = fresh; spurt $file, @x;
    is $file.slurp, "2 4 6 1", 'spurt';
    for <print put say spurt> -> $name {
        my @y = fresh;
        my $handle = $file.open(:w);
        $handle."$name"(@y);
        $handle.close;
        is $file.slurp.chomp, ($name eq 'say' ?? "[(2 4 6) 1]" !! "2 4 6 1"), "IO::Handle.$name";
    }
    my @y = fresh;
    my $handle = $file.open(:w);
    $handle.print(@y);
    $handle.close;
    is $file.slurp, "2 4 6 1", 'IO::Handle.print by its name';
    @y = fresh;
    $handle = $file.open(:w);
    $handle.printf("%s-%s", @y);
    $handle.close;
    is $file.slurp, "2 4 6-1", 'IO::Handle.printf';
    my %h = a => (1, 2).map(* * 2);
    $file.spurt(%h);
    is $file.slurp, "a\t2 4", 'the values of a hash';
    my @z = fresh;
    $file.spurt([[@z,],]);
    is $file.slurp, "2 4 6 1", 'nested arrays';
}

# Processes
{
    my @x = fresh;
    is run($*EXECUTABLE, "-e", 'print @*ARGS.raku', @x, :out).out.slurp(:close),
        '["2 4 6", "1"]', 'run';
}

# Strings
{
    my @x = fresh; is "a".subst("a", @x), "2 4 6 1", '.subst with a list for the replacement';
    @x = fresh; is "2 4 6 1".subst(@x, "z"), "z", '.subst with a list to look for';
    @x = fresh; ok "2 4 6 1".contains(@x), '.contains';
    @x = fresh; is "x2 4 6 1".index(@x), 1, '.index';
    @x = fresh; ok "2 4 6 1".starts-with(@x), '.starts-with';
    @x = fresh; ok "2 4 6 1".ends-with(@x), '.ends-with';
    @x = fresh; is "2 4 6 1".indices(@x), (0,), '.indices';
    @x = fresh; is sprintf("%s-%s", @x), "2 4 6-1", 'sprintf';
    @x = fresh; is "x".IO.add(@x).Str, "x/2 4 6/1", 'IO::Path.add';
    @x = fresh; is IO::Path.new(@x).Str, "2 4 6 1", 'IO::Path.new';
    @x = fresh; is $*SPEC.catfile("a", @x), "a/2 4 6/1", '$*SPEC.catfile';
    @x = fresh; is X::AdHoc.new(payload => @x).message, "2 4 6 1", 'the message of a payload';
    my @code = "[", (1, 2).map({ "$_," }), "]";
    is-deeply @code.EVAL, [1, 2], '.EVAL';
}

# Sets
{
    my @x = fresh; is (@x (|) (1,)).keys.map(*.gist).sort, ("(2 4 6)", "1"), '(|)';
    @x = fresh; is (@x (-) (1,)).gist, "Set((2 4 6))", '(-)';
    @x = fresh; is (@x (^) (1,)).gist, "Set((2 4 6))", '(^)';
    @x = fresh; is Set.new(@x).keys.map(*.gist).sort, ("(2 4 6)", "1"), 'Set.new';
    @x = fresh; is set(@x).keys.map(*.gist).sort, ("(2 4 6)", "1"), 'set';
}

# Repetition
{
    my @x = fresh;
    is-deeply (@x[0] xx 2).List, ((2, 4, 6), (2, 4, 6)), 'an element repeated';
    is @x[0].List, (2, 4, 6), '... can still be read';
    my $runs = 0;
    my $seq = (1, 2).map({ $runs++; $_ * 2 });
    my $twice = $seq xx 2;
    is $twice.gist, "((2 4) (2 4))", 'a Seq in a variable repeated';
    is $seq.gist, "(2 4)", '... can still be read';
    is $runs, 2, '... and its block has run once for each element';
}

# Matching
{
    my @x = fresh; ok @x ~~ "2 4 6 1", 'an array against a string';
    @x = fresh; ok "2 4 6 1" ~~ @x.Str, 'a string against the text of an array';
    @x = fresh; is @x.first("2 4 6").gist, "(2 4 6)", '.first of a string';
    @x = fresh; is @x.grep("2 4 6").elems, 1, '.grep of a string';
    @x = fresh; is @x.grep((2, 4, 6)).elems, 1, '.grep of a list';
    @x = fresh; given @x { when "2 4 6 1" { pass 'when' }; default { flunk 'when' } }
}

# .flat(:hammer)
{
    my @x = fresh; is-deeply @x.flat(:hammer).List, (2, 4, 6, 1), '.flat(:hammer)';
}

# An array that stores what it is given leaves the .map unread.
{
    my $runs = 0;
    my @x;
    @x.push((1, 2).map({ $runs++; $_ }));
    my @y;
    @y.push(@x);
    is $runs, 0, '.push of an array runs nothing';
    is @y[0][0].List, (1, 2), '... and the elements come when they are read';
}

use Test;

# RUN-MAIN calls the routine it is given, also one declared in a routine or a
# block (#23717).

plan 15;

class Quiet { has $.text = ''; method print(*@a) { $!text ~= @a.join; True }; method say(*@a) { $!text ~= @a.join ~ "\n"; True } }

sub run(@args, *%opts) {
    my %*SUB-MAIN-OPTS = %opts;
    my $got;
    my sub MAIN(*@p, *%n) { $got = (@p.List, %n.Map) }
    temp @*ARGS = @args;
    RUN-MAIN(&MAIN, Nil);
    $got
}
is-deeply run(["a", "b"]), (("a", "b"), Map.new), 'positional arguments';
is-deeply run(["--x=1", "--name=n", "a"])[1]<name>, 'n', 'a named argument';
is-deeply run(["--v", "--/w"])[1], Map.new((v => True, w => False)), 'flags';
is-deeply run(["a", "--x"], :named-anywhere), (("a",), Map.new((x => True))), 'options after positionals';
is-deeply run([]), ((), Map.new), 'no arguments';
is-deeply run(["a"])[0], ("a",), 'each call sees its own variables';

{
    my $got;
    my sub handler(Int $i, Bool :$v) { $got = ($i + 1, $v) }
    temp @*ARGS = "--v", "5";
    RUN-MAIN(&handler, Nil);
    is-deeply $got.List, (6, True), 'a typed sub of another name';
}
{
    my $got;
    temp @*ARGS = ("7",);
    RUN-MAIN(sub ($x) { $got = +$x }, Nil);
    is $got, 7, 'an anonymous sub';
}
{
    my $got;
    my multi sub M(Int $x) { $got = "Int $x" }
    my multi sub M('a', $y) { $got = "a $y" }
    temp @*ARGS = ("7",);
    RUN-MAIN(&M, Nil);
    is $got, 'Int 7', 'a multi sub';
    @*ARGS = "a", "b";
    RUN-MAIN(&M, Nil);
    is $got, 'a b', 'and its other candidate';
}
{
    my $exit; my $called = False;
    my $err = Quiet.new;
    {
        my $*ERR = $err;
        my &*EXIT = { $exit = $_ };
        my sub MAIN($alpha, Bool :$gamma) { $called = True }
        temp @*ARGS = ();
        RUN-MAIN(&MAIN, Nil);
    }
    nok $called, 'a sub that does not fit is not called';
    is $exit, 2, 'the exit code';
    ok $err.text.contains('alpha'), 'the usage names the positional';
    ok $err.text.contains('gamma'), 'and the option';
}
{
    my $exit; my $err = Quiet.new;
    {
        my $*ERR = $err;
        my &*EXIT = { $exit = $_ };
        my sub MAIN('never') { }
        my sub GENERATE-USAGE(&m, *@p, *%n) { "usage of @p.join('+')" }
        temp @*ARGS = "a", "b";
        RUN-MAIN(&MAIN, Nil);
    }
    is $err.text.trim, 'usage of a+b', 'a lexical GENERATE-USAGE';
}

use Test;

# How the command line becomes the arguments of `MAIN`: the rules of rakudo's
# default `ARGS-TO-CAPTURE` (#23531, from RakuLaws S19-command-line).

sub main-out(Str $code, *@args) {
    my $p = run $*EXECUTABLE, '-e', $code, |@args, :out, :err;
    my $out = $p.out.slurp(:close);
    my $err = $p.err.slurp(:close);
    ($out ~ $err).trim ~ ($p.exitcode ?? " exit=$p.exitcode()" !! '')
}

my $show = 'sub MAIN(*@p, *%n) { print @p.raku, %n.sort.map({ .key ~ "=" ~ .value.raku }).join(" ") }';

subtest 'words' => {
    is main-out($show, <-n=7 --n>), '[]n=$[IntStr.new(7, "7"), Bool::True]',
        'a repeated option collects its values';
    is main-out($show, <--x=True Less 3+4i>),
        '[Order::Less, ComplexStr.new(<3+4i>, "3+4i")]x=Bool::True',
        'an option value can name an enum value';
    is main-out($show, '-é', 'é'), '["é"]é=Bool::True', 'an option name need not be ASCII';
    is main-out($show, <:x :y=3 :/z -/w>),
        '[]w=Bool::False x=Bool::True y=IntStr.new(3, "3") z=Bool::False',
        'a colon is a short option too, and a slash negates either';
    is main-out($show, <- a>), '["-", "a"]', 'a dash alone is a positional';
    is main-out($show, <-- a -- b>), '["a", "--", "b"]', 'a second -- is an argument';
    is main-out($show, <a b -- c>), '["a", "b", "--", "c"]',
        'a -- that comes after the second positional is an argument';
    is main-out($show, <a -- b>), '["a", "b"]', 'one right after the first is not';
    is main-out($show, '--x=a=b', '--y='), '[]x="a=b" y=IntStr.new(0, "")',
        'a value is everything after the first =';
}

subtest '%*SUB-MAIN-OPTS' => {
    my $bundling = 'my %*SUB-MAIN-OPTS = :bundling; ' ~ $show;
    is main-out($bundling, '-aéa', '--abc'), '[]a=$[Bool::True, Bool::True] abc=Bool::True é=Bool::True',
        ':bundling splits a short option into letters';
    like main-out($bundling, '-/ab'), /"Can't combine bundling with explicit negation"/,
        'but not a negated one';
    like main-out($bundling, '-ab=3'), /"Can't combine bundling with explicit arguments"/,
        'nor one with a value';
    is main-out('my %*SUB-MAIN-OPTS = :allow-no; ' ~ $show, <--no-x a --no-y>),
        '["a", "--/y"]x=Bool::False', ':allow-no respells --no-x as --/x';
    is main-out('my %*SUB-MAIN-OPTS = :numeric-suffix-as-value; ' ~ $show, <-j42 -k -ab3>),
        '[]ab3=Bool::True j=IntStr.new(42, "42") k=Bool::True',
        ':numeric-suffix-as-value';
    is main-out('my %*SUB-MAIN-OPTS = coerce-allomorphs-to => Int; ' ~ $show, <--x=3.7 5 a>),
        '[5, "a"]x=3', ':coerce-allomorphs-to applies to every value';
    like main-out('my %*SUB-MAIN-OPTS = coerce-allomorphs-to => Bool; ' ~ $show, <5>),
        /'Unsupported allomorph coercion: Bool'/, 'and refuses other types';
}

subtest 'options that need a value' => {
    is main-out('sub MAIN(Int :$n, *@p) { print $n.raku, @p.raku }', <--n 5>),
        'Bool::True[IntStr.new(5, "5")]', 'Int takes True, so --n is a flag';
    is main-out('sub MAIN(Str :$n, *@p) { print $n.raku, @p.raku }', <--n -- a>),
        '"--"["a"]', 'Str does not, so --n takes the next word';
    is main-out('sub MAIN(Str :$n, *@p) { print $n.raku, @p.raku }', '--n=', 'a'),
        '"a"[]', 'also when its own value is empty';
    is main-out('sub MAIN(:@n, *@p) { print @n.raku, @p.raku }', <--n 5>),
        '(IntStr.new(5, "5"),)[]', 'a single value binds an array parameter';
    is main-out('sub MAIN(:@n, *@p) { print @n.raku, @p.raku }', <--n=5 --n=6>),
        '[IntStr.new(5, "5"), IntStr.new(6, "6")][]', 'and so do several';
}

subtest 'which MAIN' => {
    is main-out('sub MAIN(Rat $x) { print $x.raku }', '3.5'), 'RatStr.new(3.5, "3.5")',
        'a parameter gets the allomorph';
    like main-out('sub MAIN(Num $x) { print $x.raku }', '3'), /^ 'Usage:' .* 'exit=2' $/,
        'an integer is not a Num';
    is main-out('sub MAIN(Bool $x) { print $x.raku }', 'True'), 'Bool::True',
        'a Bool positional';
    like main-out('sub MAIN(Bool :$n) { print $n.raku }', <--n --n>), /^ 'Usage:'/,
        'a repeated flag is a list, which is not a Bool';
    is main-out('enum E <aa bb>; sub MAIN($x) { print $x.raku }', 'E::bb'), 'E::bb',
        'a qualified enum value';
    is main-out('module M { enum E <aa bb> }; sub MAIN(M::E $x) { print $x.raku }', 'bb'), 'E::bb',
        'a value of an enum only the signature names';
    is main-out('multi MAIN(5) { print "five" }; multi MAIN($x) { print "other" }', '05'), 'five',
        'a literal parameter compares by value';
    is main-out('multi MAIN("5") { print "five" }; multi MAIN($x) { print "other" }', '5'), 'five',
        'and a string literal by the text';
    like main-out('multi MAIN(Int $x) { print 1 }; multi MAIN(Str $x) { print 2 }', '5'),
        /'Ambiguous call'/, 'an allomorph is as much an Int as a Str';
}

subtest 'usage hooks' => {
    is main-out('sub GENERATE-USAGE(&m, |c) { &*GENERATE-USAGE(&m, |c) ~ "!" }; sub MAIN($x) { }', <a b>),
        "Usage:\n  -e '...' <x>! exit=2", '&*GENERATE-USAGE is the default generator';
    my $p = run $*EXECUTABLE, '-e', 'sub GENERATE-USAGE(&m, |c) { c.raku }; sub MAIN($x) { }',
        '--help', :out, :err;
    is $p.out.slurp(:close).trim, '\(:help(Bool::True))', 'the usage --help asks for is output';
    $p.err.slurp(:close);
}

done-testing;

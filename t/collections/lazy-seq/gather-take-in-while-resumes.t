use Test;

# A `take` inside a `while`/`until` or C-style `loop` body suspends the gather
# at the take itself, as in a `for` body: the consumer sees the value before
# the rest of the iteration runs (#21421, Getopt::Std).

plan 8;

{
    my @log;
    for gather { my $i = 0; while $i++ < 2 { take $i; @log.push("after $i") } } {
        @log.push("body $_");
    }
    is @log.join(','), 'body 1,after 1,body 2,after 2',
        'a while body continues after the consumer saw the take';
}

{
    my @log;
    for gather { loop (my $i = 0; $i < 2; $i++) { take $i; @log.push("after $i") } } {
        @log.push("body $_");
    }
    is @log.join(','), 'body 0,after 0,body 1,after 1',
        'a C-style loop body continues after the consumer saw the take';
}

{
    my @log;
    for gather { my $i = 0; until $i++ >= 2 { take $i; @log.push("after $i") } } {
        @log.push("body $_");
    }
    is @log.join(','), 'body 1,after 1,body 2,after 2', 'an until body as well';
}

{
    my @o;
    @o.push(.value) for gather {
        my $x = "q"; my $i = 0;
        while $i++ < 1 { take "a" => $x; $x = "" }
    };
    is-deeply @o, ["q"], 'a Pair over a container is read before the body resets it';
}

{
    my @args = <--help me>;
    my %opts;
    %opts{.key}.push(.value) for gather {
        my $x = @args.shift.substr(1);
        while $x ~~ /^ $<opt> = [ . ] $<rest> = [ .* ] $/ {
            $x = ~$<rest>;
            if $x ne '' { take ~$<opt> => $x; $x = '' }
        }
    };
    is-deeply %opts, %('-' => ['help']), 'the Getopt::Std option loop';
}

is-deeply (gather { my $i = 0; while $i < 5 { take 10 + (take $i); $i++ } })[^4].List,
    (0, 10, 1, 11), 'a take in the middle of an expression resumes with its operand stack';

is-deeply (gather { my $n = 0; while True { take $n++ } })[^5].List, (0, 1, 2, 3, 4),
    'an infinite while gather is pulled lazily';

is-deeply (gather { my $i = 0; while $i++ < 3 { for 1..2 { take "$i-$_" } } })[^5].List,
    <1-1 1-2 2-1 2-2 3-1>, 'a for loop nested in a while body still resumes';

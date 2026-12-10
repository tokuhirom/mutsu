use Test;

# A die in the body of a `whenever` inside a `supply { }` block quits that
# supply, so the consuming `whenever`'s QUIT phaser handles it, also when the
# inner source is a finite one (`Supply.from-list`) that mutsu replays inline
# (HTTP::Request::Supply's `parse-http` dies with X::...::BadRequest there).

plan 6;

class X::Bad is Exception { has $.reason; method message { "bad $!reason" } }

{
    my $conn = Supply.from-list(1, 2);
    my $s = supply { whenever $conn -> $c { emit $c; die X::Bad.new(reason => 'r') if $c == 2 } };
    my @got;
    my $quit;
    react {
        whenever $s -> $v {
            @got.push: $v;
            QUIT { when X::Bad { $quit = .^name } }
        }
    }
    is-deeply @got, [1, 2], 'values emitted before the die arrive';
    is $quit, 'X::Bad', 'QUIT sees the exception from the inner whenever';
}

{
    my $s = supply { whenever Supply.from-list(1, 2) -> $c { die "boom" if $c == 2 } };
    my $quit;
    react { whenever $s { QUIT { default { $quit = .message } } } }
    is $quit, 'boom', 'a die with nothing emitted reaches QUIT';
}

{
    my $s = supply { whenever Supply.from-list(1) -> $c { die "unhandled" } };
    throws-like { react { whenever $s { } } }, Exception, message => 'unhandled',
        'without a QUIT phaser the react dies with the exception';
}

{
    my $up = supply { whenever Supply.from-list(1, 2) -> $c { die "inner" if $c == 2; emit $c } };
    my $mid = supply { whenever $up -> $v { emit $v * 10 } };
    my @got;
    my $quit;
    react {
        whenever $mid -> $v {
            @got.push: $v;
            QUIT { default { $quit = .message } }
        }
    }
    is $quit, 'inner', 'a die two stages up reaches the outer QUIT';
    is-deeply @got, [10], 'the value before the die passed through';
}

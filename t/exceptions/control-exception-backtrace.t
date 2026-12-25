use v6;
use Test;

# The exception a CONTROL block is given has the backtrace, the text and the
# role of rakudo's control exceptions (#24273).

plan 17;

sub warner { warn "careful" }

sub frames($e) { $e.backtrace.list.map(*.subname).grep(*.chars).grep(* ne '<unit>').List }

{
    my $seen;
    { CONTROL { when CX::Warn { $seen = $_; .resume } }; warner }
    is $seen.message, 'careful', 'message of a warning';
    is frames($seen), <warn warner>, 'frames of a warning';
    is $seen.backtrace.list.first(*.subname eq 'warner').line, 9, 'line of the warning';
    like $seen.gist, /^ careful \n .* 'in sub warner at' /, 'gist ends with the backtrace';
    is $seen.Str, 'careful', 'Str is the message';
}

{
    my $seen;
    { CONTROL { default { $seen = $_; .resume } }; my $x = "a" ~ Any }
    isa-ok $seen.backtrace, Backtrace, 'a warning of an operator has a backtrace';
}

{
    my $text;
    { CONTROL { default { $text = .message; .resume } }; warn "one\n  in two" }
    is $text, "one\n  in two", 'a warning keeps its lines';
}

{
    my @seen;
    sub taker { take 1 }
    { CONTROL { default { @seen = .message, frames($_); .resume } }; taker }
    is @seen[0], '<take control exception>', 'message of a take';
    is @seen[1], <take taker>, 'frames of a take';
}

{
    my @seen;
    for 1 { CONTROL { default { @seen = .message, .Str, .backtrace.list.elems } }; next }
    is-deeply @seen, ['<next control exception>', '<next control exception>', 0], 'a next has no frames';
}

{
    my $seen;
    { CONTROL { when X::Control { $seen = .^name; .resume } }; warn "x" }
    is $seen, 'CX::Warn', 'a warning matches X::Control';
    for 1 { CONTROL { when X::Control { $seen = .^name } }; last }
    is $seen, 'CX::Last', 'a last matches X::Control';
}

ok CX::Take ~~ X::Control, 'the type object does X::Control';
ok CX::Take ~~ Exception, 'and is an Exception';
is CX::Next.new.Str, '<next control exception>', 'Str of an unthrown control exception';
is CX::Warn.new.gist, 'Unthrown CX::Warn with no message', 'gist of an unthrown empty warning';

{
    my $proc = run $*EXECUTABLE, '-e',
        '{ CONTROL { default { say "handler"; .throw } }; take 3 }', :out, :err;
    is $proc.out.slurp(:close), "handler\n", '.throw in the handler does not run it again';
    $proc.err.slurp(:close);
}

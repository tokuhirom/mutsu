use Test;

plan 5;

# rakudo's `warn` answers 0 once the warning is resumed, whoever resumes it.
# Git::Config writes `my $fh = open(...) || warn(...)` and then tests
# `$fh ~~ IO::Handle`: the 0 must reach the caller.

{
    my $r = quietly warn "silenced";
    is $r, 0, 'quietly warn returns 0';
    isa-ok $r, Int, 'quietly warn returns an Int';
}

{
    my $r;
    {
        $r = warn "resumed by CONTROL";
        CONTROL { when CX::Warn { .resume } }
    }
    is $r, 0, 'warn resumed by a CONTROL block returns 0';
}

{
    my $*ERR = class { method print(*@) { True }; method say(*@) { True } }.new;
    my $fh = (Nil || warn "no file");
    is $fh, 0, '`X || warn ...` is 0 with the default handler';
    nok $fh ~~ IO::Handle, 'and is not an IO::Handle';
}

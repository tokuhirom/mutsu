use v6;
use Test;

# A control exception that the program built goes to the CONTROL blocks, also
# out of a Failure; with none it is "control exception without handler".

plan 15;

my class Mine does X::Control { method message { "mine" } }

sub failing($exception) { fail $exception }

throws-like { sink failing(CX::Next.new) }, X::ControlFlow,
    message => 'control exception without handler', 'a sunk Failure of CX::Next';
throws-like { sink failing(Mine.new) }, X::ControlFlow,
    message => 'control exception without handler', 'a sunk Failure of a user class';
throws-like { Mine.new.throw }, X::ControlFlow, 'a thrown one';
throws-like { die Mine.new }, X::ControlFlow, 'die with one';
throws-like { my $x = failing(CX::Warn.new(message => "q")); $x + 1 }, X::ControlFlow,
    'a use of the Failure';

{
    my @seen;
    {
        CONTROL { default { @seen.push: .^name; .resume } }
        sink failing(CX::Done.new);
        @seen.push: 'after';
    }
    is-deeply @seen, ['CX::Done', 'after'], 'a CONTROL block takes it and resumes';
}

{
    my @seen;
    {
        CONTROL { default { @seen.push: .message } }
        sink failing(Mine.new);
        @seen.push: 'not reached';
    }
    is-deeply @seen, ['mine'], 'a CONTROL block takes one of a user class';
}

# What `.resume` goes on with.
for <proceed succeed done> -> $word {
    my @seen;
    my &code = {
        CONTROL { default { @seen.push: .^name; .resume } }
        given $word {
            proceed if $word eq 'proceed';
            succeed if $word eq 'succeed';
            done    if $word eq 'done';
            @seen.push: 'after';
        }
    };
    code();
    is-deeply @seen, ["CX::{$word.tc}", 'after'], "$word goes on after a .resume";
}

{
    my @seen;
    {
        CONTROL { default { @seen.push: .^name; .resume } }
        CX::Next.new.throw;
        @seen.push: 'after';
    }
    is-deeply @seen, ['CX::Next', 'after'], 'a CX::Next that the program threw resumes';
}

throws-like { { CONTROL { default { .resume } }; next } }, Exception,
    message => 'This exception is not resumable', '`next` does not';
throws-like { { CONTROL { default { .resume } }; last } }, Exception,
    message => 'This exception is not resumable', '`last` does not';

{
    my $kept;
    { die "x"; CATCH { default { $kept = $_ } } }
    throws-like { $kept.resume }, Exception,
        message => 'Too late to resume this exception', 'an exception handled before';
}
throws-like { X::AdHoc.new.resume }, Exception,
    message => 'Can only resume an exception object', 'an exception never thrown';

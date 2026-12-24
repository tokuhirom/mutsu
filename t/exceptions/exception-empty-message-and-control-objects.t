use Test;

# Exceptions with an empty message, and control exceptions built by hand
# (#23645).

plan 12;

{
    try die '';
    is $!.message, '', '`die ""` keeps the empty message';
    unlike $!.gist, /Unexplained/, 'and its gist says no more';
}
{
    my $f = do { sub f { fail '' }; f };
    is $f.exception.message, '', '`fail ""` too';
    $f.so;
}
is X::AdHoc.new.message, 'Unexplained error', 'without a payload it is unexplained';
is X::AdHoc.new(payload => '').message, '', 'an empty payload is not';

is CX::Warn.new(message => 'hi').message, 'hi', 'a CX::Warn has its message';
is CX::Next.new.message, '<next control exception>', 'any other one names its kind';
throws-like { CX::Warn.new(message => 'hi').throw }, X::ControlFlow,
    message => 'control exception without handler', 'nothing handles a thrown one';
throws-like { CX::Next.new.throw }, X::ControlFlow, 'of any kind';

my @seen;
{
    CONTROL { default { @seen.push: .^name; .resume } }
    CX::Warn.new(message => 'hi').throw;
    @seen.push: 'after';
}
is-deeply @seen, ['CX::Warn', 'after'], 'a CONTROL block takes it and resumes';

for '/a @ b/', '/a@/' -> $code {
    throws-like { EVAL $code }, X::Syntax::Regex::UnrecognizedMetachar, "a lone `@`: $code";
}

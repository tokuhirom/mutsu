use Test;
use lib $?FILE.IO.parent(3).add('lib');

plan 8;

{
    use StatementNames :functions;
    class Sink { method take($key, $value) { $value } }
    sub identity($x) { $x }
    is Sink.take('key', default), 17, 'a tagged import after a comma (#25364)';
    is identity(default), 17, 'the first argument is also a term';
    is identity(whenever), 23, 'another statement control can name a routine';
}

sub diagnostic($code) {
    use MONKEY-SEE-NO-EVAL;
    my $error;
    { EVAL $code; CATCH { default { $error = $_ } } }
    $error.?message // ''
}
like diagnostic('say(1, default)'), /'Undeclared routine'/, 'an unknown argument names a routine';
like diagnostic('say(default)'), /'Undeclared routine'/, 'an unknown first argument names a routine';
like diagnostic('(default)'), /'Whitespace required'/, 'grouping opens a statement';
like diagnostic('say(1, (default))'), /'Whitespace required'/, 'nested grouping opens a statement';
like diagnostic('say(1, if)'), /'Whitespace required'/, 'a modifier still requires whitespace';

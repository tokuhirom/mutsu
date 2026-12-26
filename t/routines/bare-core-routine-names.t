use Test;

# The name of a core routine with nothing after it. rakudo decides by the name:
# a word Perl 5 programs call without an argument is X::Obsolete, a list
# constructor asks for `()`, any other name is a call without arguments, which
# the compile-time argument check then refuses.

plan 39;

# A refusal, alone or with others of the same word (X::Comp::Group).
sub refusal(Str $code) {
    try EVAL $code;
    with $! {
        $_ ~~ X::Comp::Group ?? (.panic, |.sorrows, |.worries).map(*.^name).join(' ') !! .^name
    }
    else { 'accepted' }
}

like refusal("my \$x = $_;"), /'X::Obsolete'/, "a bare $_"
    for <abs chomp chop chr cos defined exp fc lc log mkdir ord print reverse
         rmdir say sin split sqrt uc unlink>;

like refusal("sub f \{ $_ \}"), /'X::Comp::AdHoc'/, "a bare $_"
    for <any all one none set bag put>;

like refusal("my \$x = $_;"), /'X::TypeCheck::Argument'/, "a bare $_"
    for <chars index push>;

like refusal('say (chars, 1)'), /'X::TypeCheck::Argument'/, 'before a comma';
throws-like 'reverse', X::Comp::Group, 'at the end of the source';

# Names that are something else.
{
    my \log = 5;
    is (log, 1).join('-'), '5-1', 'a declared term';
    is log.Str, '5', 'a declared term before a method call';
}
is EVAL('my $r = say-it; sub say-it { 7 }; $r'), 7, 'a routine of another name';
is-deeply EVAL('(reverse => 1, log => 2)').Hash, {reverse => 1, log => 2}, 'pair keys';

lives-ok { EVAL 'use isms <Perl5>; print;' }, 'use isms allows the Perl 5 words';
like refusal('use isms <Perl5>; no isms; say;'), /'X::Obsolete'/, '`no isms` ends it';

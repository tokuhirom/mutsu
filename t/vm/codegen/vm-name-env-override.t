use Test;

plan 8;

# `$*VM.name` is `mutsu` (docs/rakudo-divergences.md D1). `MUTSU_VM_NAME`
# overrides the reported name, so a build script that only knows MoarVM
# (LibraryMake's `get-vars`) can run with `MUTSU_VM_NAME=moar`; reporting
# `moar`, `$*VM.config` also carries the MoarVM build keys such a script
# reads (#20156).

sub probe(%env) {
    my %child-env = %*ENV;
    %child-env<MUTSU_VM_NAME>:delete;
    %child-env{.key} = .value for %env;
    my $code = 'print $*VM.name, "|", $*VM.config<name>, "|", ($*VM.config<ldusr> // "-"), "|", ($*VM.config<make> // "-"), "|", $*VM.precomp-ext';
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :env(%child-env);
    $proc.out.slurp(:close).split('|');
}

{
    my @got = probe({});
    is @got[0], 'mutsu', 'the default VM name is mutsu';
    is @got[1], 'mutsu', '... and so is config<name>';
    is @got[2], '-', '... with no MoarVM ldusr key';
}
{
    my @got = probe({ MUTSU_VM_NAME => 'moar' });
    is @got[0], 'moar', 'MUTSU_VM_NAME=moar reports moar';
    is @got[1], 'moar', '... in config<name> too';
    is @got[2], '-l%s', '... with the MoarVM ldusr pattern';
    ok @got[3].chars, '... and a make program';
    is @got[4], 'mutsu', 'the precompilation target stays mutsu';
}

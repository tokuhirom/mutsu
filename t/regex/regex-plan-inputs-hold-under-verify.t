use Test;

# A static rule plan records the token-registry questions its parse asked
# (ADR-17640 §2.1). Under MUTSU_PRECOMP_VERIFY=1 every plan the parse memo
# serves is checked against those answers again; a mismatch exits 70. This
# runs grammars whose plans ask each kind of question -- a token defined or
# not, a built-in class overridden, a `<+name>` class fold -- including a
# subclass that changes an answer, and checks both the exit status and the
# matches.
plan 2;

my $dir = $*TMPDIR.add("mutsu-plan-inputs-{$*PID}");
$dir.mkdir;
my $script = $dir.add('grammars.raku');
$script.spurt: q:to/SCRIPT/;
    grammar G {
        token TOP   { <word>+ % <sep> }
        token word  { <+alpha +dash>+ }
        token dash  { '-' }
        token sep   { ',' }
        token alpha { <[a..z]> }
    }
    grammar H is G {
        token dash  { '_' }
        token sep   { ';' }
    }
    # `:rule<word>` fetches the class-fold plan from the parse memo on every
    # call after the first, which is where verify re-asks its questions.
    for ^3 {
        say G.parse('ab-c,d').so, ' ', H.parse('ab_c;d').so, ' ',
            G.parse('ab_c').so, ' ', H.parse('ab-c').so, ' ', G.parse('aB').so, ' ',
            G.parse('ab-c', :rule<word>).so, ' ', H.parse('ab_c', :rule<word>).so;
    }
    SCRIPT

my %env = %*ENV;
%env<MUTSU_PRECOMP_VERIFY> = '1';
my $proc = run($*EXECUTABLE, $script.Str, :out, :err, :%env);
my $out = $proc.out.slurp(:close);
my $err = $proc.err.slurp(:close);
is $proc.exitcode, 0, 'every served plan still gets its recorded answers' or diag $err;
is $out, "True True False False False True True\n" x 3, 'each grammar matches with its own tokens';

LEAVE { run 'rm', '-rf', $dir.Str }

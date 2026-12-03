use Test;
use lib 'roast/packages/Test-Helpers';
use Test::Util;

# #20117: `.wrap` on an imported `proto` runs the wrapper for a call with only
# named arguments, also when the module comes from the precompilation cache
# (where the imported routine is a dispatcher carrying its candidates, whose
# candidate resolution used to run ahead of the wrap chain). LLM::DWIM's test
# wraps `&llm-chat` and calls it as `llm-chat(:$prompt, ...)`.
plan 6;

my $dir = make-temp-dir;
my $lib = $dir.add('lib');
$lib.mkdir;
%*ENV<XDG_CACHE_HOME> = $dir.add('cache').Str;

$lib.add('WrapProto.rakumod').spurt: q:to/MODULE/;
    unit module WrapProto;
    proto sub chat(|) is export {*}
    multi sub chat(:$prompt = '', *%rest) { "orig $prompt" }
    multi sub chat(Int $n) { "int $n" }
    MODULE

my $script = $dir.add('program.raku');
$script.spurt: q:to/PROGRAM/;
    use WrapProto;
    my $calls = 0;
    &chat.wrap: -> |c { $calls++; "w(" ~ callsame() ~ ")" };
    say chat(prompt => "x");
    say chat(5);
    say $calls;
    PROGRAM

sub run-program() {
    my $proc = run($*EXECUTABLE, '-I', $lib.Str, $script.Str, :out, :err);
    %( out => $proc.out.slurp(:close), err => $proc.err.slurp(:close), exit => $proc.exitcode )
}

my $expected = "w(orig x)\nw(int 5)\n2\n";

my %cold = run-program();
is %cold<exit>, 0, 'cold run succeeds';
is %cold<out>, $expected, 'cold run: a named-only and a positional call both run the wrapper';

my %warm = run-program();
is %warm<exit>, 0, 'warm run succeeds';
is %warm<out>, $expected, 'warm run (cached module): the named-only call runs the wrapper too';

my %again = run-program();
is %again<exit>, 0, 'a second warm run succeeds';
is %again<out>, $expected, 'and still runs the wrapper';

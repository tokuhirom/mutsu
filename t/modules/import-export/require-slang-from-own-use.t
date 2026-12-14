use Test;
use lib 't/lib';

plan 3;

# A file loaded with `require` is compiled as its own unit: a `use` in it
# loads as the parser reaches it, so a slang that module's `sub EXPORT`
# defines applies to the statements after it in that file (#22188, the
# shape of BDD::Behave's spec files run by its runner).

my $file = $*PROGRAM.parent.parent.parent.add('lib/require-let-lexical-slang-fixture.raku');
my $path = $file.absolute;
my $*REQUIRED-LET;
require "$path";
pass 'the required file compiles with the slang it activates';
is $*REQUIRED-LET, 'value of answer',
    'a lexical the slang merged is a bareword in the required file';

# Compiling a `use` of the module afterwards still activates its slang:
# the require above did not leave a scan of it cached without the slang.
use MONKEY-SEE-NO-EVAL;
is EVAL(q:to/CODE/), 'value of later', 'a later compile still sees the slang';
    use LetLexicalSlangUser;
    let(:later, 1);
    later
    CODE

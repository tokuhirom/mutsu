use v6;
use nqp;
use Test;

# A promise's `$!dynamic_context` is the dynamic scope behind that of the code
# whose `$*PROMISE` it is (#24424): how ParaSeq hands its caller's dynamic
# variables to the work it cues.

plan 14;

sub cue-with-context(&callable) {
    my $promise := Promise.new;
    nqp::bindattr($promise, Promise, '$!dynamic_context', nqp::ctx);
    my &code := { my $*PROMISE := $promise; callable() };
    my $done := Promise.new;
    $*SCHEDULER.cue: {
        CATCH { default { $done.break($_) } }
        $done.keep(code());
    }
    await $done
}

my $*WORD = 'foo';
my @*WORDS = <a b>;
my %*COUNTS = a => 1;
is cue-with-context({ $*WORD }), 'foo', 'a scalar of the caller';
is cue-with-context({ @*WORDS.join }), 'ab', 'an array of the caller';
is cue-with-context({ %*COUNTS<a> }), 1, 'a hash of the caller';
is cue-with-context({ my $*WORD = 'own'; $*WORD }), 'own', 'its own comes first';
is cue-with-context({ $*MISSING // 'none' }), 'none', 'one the caller lacks is still missing';

sub reader { $*WORD }
is cue-with-context({ reader }), 'foo', 'also in a routine the work calls';

my $scope := Promise.new;
sub declares {
    my $*LATER = 7;
    nqp::bindattr($scope, Promise, '$!dynamic_context', nqp::ctx);
}
declares;
{
    my $*PROMISE := $scope;
    is $*LATER, 7, 'the scope outlives the routine that declared the variable';
    $*LATER = 9;
    is $*LATER, 9, '... and the variable takes an assignment';
}
is ($*LATER // 'gone'), 'gone', 'without the promise the variable is not there';

my $all := Promise.new;
sub declares-more {
    my Int $*COUNT = 7;
    my @*LIST = 7, 8;
    my %*MAP = a => 1;
    nqp::bindattr($all, Promise, '$!dynamic_context', nqp::ctx);
}
declares-more;
{
    my $*PROMISE := $all;
    $*COUNT++;
    $*COUNT += 2;
    is $*COUNT, 10, '++ and += reach the variable';
    throws-like { $*COUNT = 'a' }, X::TypeCheck::Assignment, 'its type is still checked';
    @*LIST = 1, 2;
    @*LIST[3] = 4;
    is @*LIST.elems, 4, 'an array takes a list and an element';
    %*MAP<b> = 2;
    is %*MAP.keys.sort.join, 'ab', 'a hash takes an element';
}
{
    my $*PROMISE := $all;
    is %*MAP<b>, 2, 'what was stored stays with the promise';
}

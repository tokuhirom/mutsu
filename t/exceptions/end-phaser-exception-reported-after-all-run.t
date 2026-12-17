use lib 'roast/packages/Test-Helpers/lib';
use Test;
use Test::Util;

# An END phaser that dies does not stop the others: rakudo runs every END
# phaser, then prints the collected exceptions under one header on stderr,
# and the exit status stays what the program set (#22536).

plan 4;

is_run 'say "main"; END { die "boom" }; END { say "B"; die "p2" }',
    { :out("main\nB\n"), :0status,
      :err(/^ 'Some exceptions were thrown in END blocks:' \n
             '  X::AdHoc: p2' \n .* '  X::AdHoc: boom' \n/) },
    'every END phaser runs and the exceptions are reported in throw order';

is_run 'END { die "boom" }; exit 3;',
    { :out(''), :3status, :err(/'  X::AdHoc: boom'/) },
    'an END exception keeps the exit status';

is_run 'class X::Mine is Exception { method message { "mine" } }; END { X::Mine.new.throw }',
    { :out(''), :0status, :err(/'  X::Mine: mine'/) },
    'the report names the exception type and its message';

is_run 'END { say "A" }; END { say "B" }; say "main";',
    { :out("main\nB\nA\n"), :0status, :err('') },
    'END phasers that do not die print nothing on stderr';

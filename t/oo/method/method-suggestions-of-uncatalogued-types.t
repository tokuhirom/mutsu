use v6;
use Test;

# The methods "Did you mean" offers for built-in types and the classes that
# inherit from them (#24644).

plan 10;

sub offers(&call, *@names) {
    try call;
    my $message = $!.message;
    @names.grep({ !$message.contains("'$_'") }).join(' ')
}

is offers({ Supply.zap }, <Map map tap zip>), '', 'Supply';
is offers({ Supply.migratee }, <migrate>), '', 'one name';
is offers({ Proc::Async.startt }, <start started>), '', 'Proc::Async';
is offers({ Thread.finishh }, <finish>), '', 'Thread';
is offers({ Semaphore.acquiree }, <acquire>), '', 'Semaphore';
is offers({ Lock::Async.protectt }, <protect>), '', 'Lock::Async';

class OfSupply is Supply { }
is offers({ OfSupply.migratee }, <migrate>), '', 'a class that is a Supply';
class OfInt is Int { }
is offers({ OfInt.is-primee }, <is-prime>), '', 'a class that is an Int';
class OfException is Exception { }
is offers({ OfException.throww }, <throw>), '', 'a class that is an Exception';

try Supply.new-name-of-nothing;
unlike $!.message, /'Did you mean'/, 'nothing similar, nothing offered';

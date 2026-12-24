use Test;
use nqp;

# A raw parameter given a value has no Scalar. A closure that outlives the
# call, or runs on another thread, still knows that.

plan 8;

class Thing { }
my $var = Thing.new;

sub later($s is raw) { sub { $s.VAR.^name } }
is later(Thing.new)(), 'Thing',  'a value, asked after the call returned';
is later(42)(),        'Int',    'a literal';
is later($var)(),      'Scalar', 'a variable';

sub threaded($s is raw) { await start { $s.VAR.^name } }
is threaded(Thing.new), 'Thing',  'a value, asked on another thread';
is threaded($var),      'Scalar', 'a variable on another thread';

class Keeper {
    has $!kept;
    method keep($s is raw)  { $!kept := False ?? 1 !! $s }
    method is-it($s is raw) { nqp::eqaddr($s, $!kept) }
}

my $keeper := Keeper.new;
sub hand-over($s is raw) { await start { $keeper.keep($s) } }

my $thing := Thing.new;
hand-over($thing);
is $keeper.is-it($thing), 1, 'an object bound to an attribute on another thread is that object';
is $keeper.is-it(Thing.new), 0, '... and no other';

hand-over($var);
is $keeper.is-it($thing), 0, '... until another is bound';

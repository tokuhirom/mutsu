use Test;

# A block's `my enum` value name that equals an outer scalar's name (sans
# sigil) must not drop the block's writes to that scalar (#20757).

plan 5;

my $o;
{ my enum G <x o>; $o = 5 }
is $o, 5, 'a write to an outer scalar named like an enum value survives block exit';

my @log;
my $bb = 'outer';
{
    my enum E <aa bb>;
    @log.push: bb.Str;
    $bb = 'written';
}
is-deeply @log, ['bb'], 'the enum value is visible inside the block';
is $bb, 'written', 'the same-named scalar keeps the write';

class Zed {}
{ my enum Z <Zed> }
is Zed.^name, 'Zed', 'the enum value does not outlive its block';
nok (try EVAL 'aa'), 'a lexical enum value is gone after its block';

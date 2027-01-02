# A method that carries a phaser and ends in a call with a named argument
# answers what the call does (Selkie, #26116).
use lib 't/lib';
use Test;
use NamedBlockCaller;

plan 6;

my $left = 0;
class Owner {
    has $.v;
    method block { LEAVE $left++; lease(admit => { Owner.new(v => 1) }) }
    method pair { LEAVE $left++; lease(:admit({ Owner.new(v => 2) })) }
    method code { my &admit = { Owner.new(v => 3) }; LEAVE $left++; lease :&admit }
    method typed(--> Owner:D) { LEAVE $left++; lease(admit => { Owner.new(v => 4) }) }
    method plain { LEAVE $left++; lease |(admit => { Owner.new(v => 5) }) }
}
is Owner.block.v, 1, 'a fat-arrow argument';
is Owner.pair.v, 2, 'a colon pair';
is Owner.code.v, 3, 'a variable pair';
is Owner.typed.v, 4, 'under a return type';
is Owner.plain.v, 5, 'a flattened pair';
is $left, 5, 'the phasers ran';

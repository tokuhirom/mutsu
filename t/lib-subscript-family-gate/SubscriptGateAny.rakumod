unit module SubscriptGateAny;
multi sub postcircumfix:<[ ]>(List:D $l, Int:D $i where * > 100) is export { 'far' }

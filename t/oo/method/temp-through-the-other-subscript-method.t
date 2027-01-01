use Test;

# `temp $o<a>` of an object with only an AT-POS asked that one, and `temp $o[0]`
# of one with only an AT-KEY asked AT-KEY.

plan 15;

class Listed {
    has @.l = 4, 5, 6;
    method AT-POS($k) is rw { @!l[$k] }
}
my $listed = Listed.new;
throws-like { temp $listed<a> = 7 }, Exception, message => /'associative indexing'/, 'temp $o<a> without AT-KEY';
is-deeply $listed.l, [4, 5, 6], 'nothing was changed';
{
    temp $listed[0] = 7;
    is $listed.l[0], 7, 'temp $o[0] with AT-POS';
}
is $listed.l[0], 4, 'and back';

class Keyed {
    has %.h = a => 1;
    method AT-KEY($k) is rw { %!h{$k} }
}
my $keyed = Keyed.new;
{
    temp $keyed<a> = 7;
    is $keyed.h<a>, 7, 'temp $o<a> with AT-KEY';
}
is $keyed.h<a>, 1, 'and back';
throws-like { temp $keyed[1] = 7 }, X::OutOfRange, 'temp $o[1] without AT-POS';

# A plain store was dropped, or went to the other method.
throws-like { $listed<a> = 7; 1 }, Exception, message => /'associative indexing'/, '$o<a> = 7 without AT-KEY';
is-deeply $listed.l, [4, 5, 6], 'nothing was changed';
throws-like { $keyed[1] = 7; 1 }, X::OutOfRange, '$o[1] = 7 without AT-POS';
throws-like { $listed<a><b> = 7; 1 }, Exception, message => /'Type Listed does not'/, 'a store below the missing key';

class Pos { has @.log; method ASSIGN-POS($k, $v) { @!log.push($k => $v) } }
class Key { has @.log; method ASSIGN-KEY($k, $v) { @!log.push($k => $v) } }
my $pos = Pos.new;
throws-like { $pos<a> = 7; 1 }, Exception, message => /'associative indexing'/, 'an ASSIGN-POS takes no key';
$pos[3] = 7;
is-deeply $pos.log, [3 => 7], 'but an index';
my $key = Key.new;
throws-like { $key[1] = 7; 1 }, X::OutOfRange, 'an ASSIGN-KEY takes no index';
$key<a> = 7;
is-deeply $key.log, ['a' => 7], 'but a key';

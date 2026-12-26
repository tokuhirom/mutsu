use v6;
use Test;

# A Failure stays a Failure when it is handled: a method that it does not have,
# and one that reads it as a list, throws the exception it holds.

plan 49;

sub handled() {
    my $failure = Failure.new(X::AdHoc.new(payload => 'the reason'));
    $failure.so;
    $failure
}

sub answer(&call) {
    my $answer;
    {
        $answer = call(handled());
        CATCH { default { return .^name ~ ': ' ~ .message } }
    }
    $answer
}

my $reason = 'X::AdHoc: the reason';

is answer({ .no-such-method }), $reason, 'a method that nothing has';
is answer({ .no-such-method(1, 2) }), $reason, '... with arguments';
is answer({ .?no-such-method }), $reason, '... and with .?';

for <list iterator elems sort reverse unique squish repeated head tail minmax sum join
     Seq List Array hash Hash kv keys pairs values pick roll min max uc chars comb words lines pop> -> $name {
    is answer({ $_."$name"() }), $reason, ".$name";
}
is answer({ .map(* + 1) }), $reason, '.map';
is answer({ .grep(* > 1) }), $reason, '.grep';

is answer({ .Numeric }), NaN, 'the number of a handled Failure';
is answer({ .Rat.^name }), 'Rat', '.Rat of that number';
is answer({ .abs }), NaN, '.abs';
ok answer({ .trim }).starts-with('(HANDLED) the reason'), '.trim reads the text';
is answer({ .ord }), 40, '.ord';
is answer({ .defined }), False, '.defined';
is answer({ .item.^name }), 'Failure', '.item';
is answer({ .exception.message }), 'the reason', '.exception';

my @array = handled();
is @array.elems, 1, 'it can be stored in an array';
is @array[0].handled, True, '... as it is';
is (handled() // 5), 5, '... and // takes the other side';

class Quiet is Failure { method own { 3 } }
my $quiet = Quiet.new(X::AdHoc.new(payload => 'the reason'));
$quiet.so;
is $quiet.own, 3, 'a method of a class derived from Failure';

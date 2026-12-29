use Test;
use MONKEY-SEE-NO-EVAL;

# `.trans` with a needle that is written twice.
# Each program is run by EVAL; its output, or the first line of its error, is compared.

plan 5;

sub shows(Str $code, Str $expected) {
    my $got = '';
    {
        my $*OUT = class {
            method print(*@a) { $got ~= @a.join; True }
            method say(*@a) { $got ~= @a.map(*.gist).join ~ "\n"; True }
            method flush { True }
        }
        try EVAL $code;
        $got ~= 'ERR ' ~ $!.message.lines[0] if $!;
    }
    is $got, $expected, $code.trim;
}

shows Q:to/CODE/, "A \&LT;e> \&AMP; \"x\"\n2X4\n11\n11\nrrq\n";
    say 'A <e> & "x"'.trans(['&','<','&','<'] => ['&amp;','&lt;','&AMP;','&LT;']); say 'aXb'.trans(<a a b b> => <1 2 3 4>); say 'abab'.trans(['ab','a','ab'] => ['1','2','3']); say 'aa'.trans('aa' => '12'); say "aab".trans(['a','a'] => ['x','y'], ['b','a'] => ['q','r'])
    CODE

shows Q:to/CODE/, "11\n22\n12\n22b\n11b\n113\n";
    say 'abab'.trans(['ab','a','ab'] => ['1','2','3']); say 'abab'.trans(['a','ab','a'] => ['1','2','3']); say 'aab'.trans(['a','ab','a'] => ['1','2','3']); say 'aab'.trans(['a','a'] => ['1','2']); say 'aab'.trans(['a','a','xy'] => ['1','2','3']); say 'aaxy'.trans(['a','a','xy','xy'] => ['1','2','3','4'])
    CODE

shows Q:to/CODE/, "1\n11\n12\n12\n113\n";
    say 'abab'.trans(['ab','a','ab'] => ['1','2','3'], :squash); say 'abab'.trans(['ab','a','ab'] => ['1','2','3'], :delete); say 'aab'.trans(['a','ab','a'] => ['1','2','3'], :squash); say 'aab'.trans(['a','ab','a'] => ['1','2','3'], :delete); say 'aaxy'.trans(['a','a','xy','xy'] => ['1','2','3'], :delete)
    CODE

shows Q:to/CODE/, "2222\n11\n17\n";
    say 'abab'.trans('ab' => '1', 'ab' => '2'); say 'abab'.trans(['ab'] => ['1'], ['ab'] => ['2']); say 'abcd'.trans(['ab','ab'] => ['1'], ['cd','cd','cd'] => ['7','8'])
    CODE

shows Q:to/CODE/, "113\n22xy\n113\n11ry\n";
    say 'aaxy'.trans(['a'] => ['1'], ['a'] => ['2'], ['xy'] => ['3']); say 'aaxy'.trans(['a'] => ['1'], ['a'] => ['2']); say 'aaxy'.trans('a' => '1', 'a' => '2', ['xy'] => ['3']); say 'aaxy'.trans(['a','a'] => ['1','2'], /x/ => 'r')
    CODE

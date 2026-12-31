use Test;

# What a type object of Channel, an unstarted thread and the unread list of a
# supply answer.

plan 14;

throws-like { react { whenever Channel { flunk 'ran' } } }, Exception,
    'a `react` refuses the type object of Channel as a source',
    message => /"must be an object instance of type 'Channel'"/;
throws-like { supply { whenever Channel { emit 1 } }.list.elems }, Exception,
    '... and so does a supply block', message => /"type object of type 'Channel'"/;

for <join finish> -> $method {
    my $t = Thread.new(code => { 5 });
    throws-like { $t."$method"() }, Exception,
        "a thread that was not started has nothing to .$method",
        message => 'Could not join thread: no such process';
    $t.run;
    ok $t."$method"() === $t, '... and answers itself once it was';
    ok $t."$method"() === $t, '... a second time as well';
}

sub two { supply { emit 1; emit 2 }.list }

is (two, 1).join('-'), '1 2-1', 'the list of a supply in a joined list';
is (two, 1).Str, '1 2 1', '... in the text of a list';
is ~[two, 1], '1 2 1', '... of an array';
is (a => two).Str, "a\t1 2", '... of a pair';
is "{(two, (two, 3))}", '1 2 1 2 3', '... and nested in a string';

class Named { method Str { 'named' } }
is (supply { emit Named.new; emit 4 }.list, 1).join('-'), 'named 4-1',
    'its elements answer with their own Str';

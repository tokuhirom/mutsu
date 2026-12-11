use Test;

plan 5;

is ('ab-ab' ~~ / (\w+) { } '-' "$0" /).Str, 'ab-ab',
    'a quoted atom sees the positional capture published by the block';
is ('ab-a' ~~ / ( (\w) \w ) { } '-' "$0[0]" /).Str, 'ab-a',
    'the positional capture remains a Match with subcaptures';
is ('ab-0' ~~ / (\w+) <?{ True }> '-' "$0.from()" /).Str, 'ab-0',
    'an assertion publishes a capture with its original offsets';
quietly {
    is ('ab-cd-cd' ~~ / (\w+) { } '-' (\w+) '-' "$1" /).Str, 'ab-cd-',
        'the quoted atom reads the published snapshot before the second capture';
}
is ('ab-cd-cd' ~~ / (\w+) { } '-' (\w+) { } '-' "$1" /).Str, 'ab-cd-cd',
    'a later code block publishes the new capture';

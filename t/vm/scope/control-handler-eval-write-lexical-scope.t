use Test;

plan 9;

{
    my $m = 'before';
    CONTROL { when CX::Warn { EVAL q[$m = 'after']; .resume } }
    warn 'W';
    is $m, 'after', 'EVAL in a CONTROL handler writes the installing lexical';
}

{
    my $raise_seen;
    my $m = 'install';
    CONTROL { when CX::Warn { EVAL q[$m = 'changed']; .resume } }
    { my $m = 'raise'; warn 'W'; $raise_seen = $m }
    is "$m/$raise_seen", 'changed/raise', 'a nested warning block shadow remains distinct';
}

{
    my $callee_seen;
    sub warn-with-shadow() { my $m = 'callee'; warn 'W'; $m }
    my $m = 'install';
    CONTROL { when CX::Warn { EVAL q[$m = 'changed']; .resume } }
    $callee_seen = warn-with-shadow();
    is "$m/$callee_seen", 'changed/callee', 'a deeper warning routine shadow remains distinct';
}

{
    my $n = 0;
    CONTROL { when CX::Warn { EVAL q[$n++]; .resume } }
    warn 'one';
    warn 'two';
    is $n, 2, 'repeated handler EVAL writes accumulate';
}

{
    my $n = 0;
    CONTROL { when CX::Warn { $n++; .resume } }
    warn 'one';
    warn 'two';
    is $n, 2, 'direct handler slot writes keep their existing path';
}

{
    my $m = 'install';
    CONTROL { when CX::Warn { EVAL q[$m = 'changed']; .resume } }
    { my $m = 'middle'; { my $m = 'raise'; warn 'W'; is $m, 'raise', 'deepest shadow stays local' }; is $m, 'middle', 'middle shadow stays local' }
    is $m, 'changed', 'handler write survives two shadowing block exits';
}

{
    my $m = 'install';
    CONTROL { when CX::Warn { $m = 'changed'; .resume } }
    { my $m = 'raise'; warn 'W' }
    is $m, 'changed', 'direct CONTROL write survives a shadowing block exit';
}

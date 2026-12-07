use Test;

# A regex literal captures the invocation that lexically owns its code. The
# invocation matching it is only a caller and cannot consume its return.
plan 7;

sub live-target() {
    my $regex = rx/{ return 4 }/;
    sub match-in-caller($value) { 'a' ~~ $value; 9 }
    match-in-caller($regex);
    10;
}
is live-target(), 4, 'stored regex returns from its defining routine';

sub live-through-try() {
    my $regex = rx/<?{ return 5 }>/;
    sub match-in-caller($value) { try { 'a' ~~ $value }; 9 }
    match-in-caller($regex);
    10;
}
is live-through-try(), 5, 'a caller try does not consume a live return';

sub live-through-block() {
    my &factory = { rx/{ return 6 }/ };
    sub call-factory(&make) { make() }
    my $regex = call-factory(&factory);
    sub match-in-caller($value) { 'a' ~~ $value; 9 }
    match-in-caller($regex);
    10;
}
is live-through-block(), 6,
    'a regex made in a called block returns from its lexical routine';

sub make-dead-regex() { rx/{ return 7 }/ }
my $dead = make-dead-regex();
try { 'a' ~~ $dead }
is $!.^name, 'X::ControlFlow::Return',
    'a dead defining routine raises a catchable return exception';
like $!.message, /'immediately-enclosing Routine'/,
    'the dead-target message identifies the departed routine';

sub match-dead-in-caller($value) {
    try { 'a' ~~ $value }
    return $!.^name;
}
is match-dead-in-caller($dead), 'X::ControlFlow::Return',
    'an unrelated live caller does not revive a dead target';

sub live-quantifier-target() {
    my $regex = rx/a ** { return 8 }/;
    sub match-in-caller($value) { 'a' ~~ $value; 9 }
    match-in-caller($regex);
    10;
}
is live-quantifier-target(), 8, 'quantifier code uses the defining routine';

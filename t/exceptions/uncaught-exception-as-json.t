use Test;

# %*ENV<RAKU_EXCEPTIONS_HANDLER> = 'JSON' prints an uncaught exception as
# { "<type name>": { "message": …, <public attributes> } }.

plan 12;

sub json-of(Str $code --> Str) {
    my %env = %*ENV;
    %env<RAKU_EXCEPTIONS_HANDLER> = 'JSON';
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err, :%env;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

given json-of('class X::F is Exception { has $.a = [1, 2]; has $!c = 3; has $.d; method message { "m" ~ $!a.elems } }; X::F.new.throw') {
    ok .starts-with('{"X::F":{'), 'the type name is the key';
    ok .contains('"message":"m2"'), 'the message comes from method message';
    ok .contains('"a":[1,2]'), 'a public attribute';
    nok .contains('"c"'), 'a private attribute is left out';
    ok .contains('"d":null'), 'an undefined attribute is null';
    nok .contains('"file"'), 'the place of the throw is no attribute';
}

given json-of('class X::F is Exception { has @.e = 1, "a", 2.5, True; method message { "m" } }; X::F.new.throw') {
    ok .contains('"e":[1,"a",2.5,true]'), 'a Rat is a number';
}

given json-of('role R { method message { "from role" } }; (X::AdHoc.new(payload => "q") but R).throw') {
    ok .starts-with('{"X::AdHoc+{R}":{'), 'a mixed-in role is in the type name';
    ok .contains('"message":"from role"'), 'and its message is used';
}

given json-of('use NoSuchModuleAnywhere') {
    ok .starts-with('{"X::CompUnit::UnsatisfiedDependency+{X::Comp}":{'), 'a missing module';
    ok .contains('Could not find NoSuchModuleAnywhere'), 'with its message';
}

ok json-of('class X::F is Exception { }; X::F.new.throw').contains('{"X::F":{"message":null}}'),
    'an exception without a message';

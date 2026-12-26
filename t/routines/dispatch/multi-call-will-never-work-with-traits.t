use v6;
use Test;

# A call that no candidate of a `multi` takes is refused before anything runs,
# also when the candidates have the traits `is export` or `is default`, or the
# unit names the routine as `&m` (#24660).

plan 14;

sub out($code) {
    given run $*EXECUTABLE, '-e', "say 'ran'; $code", :out, :err {
        .out.slurp(:close), .err.slurp(:close)
    }
}

for 'multi m(Int) is export { }; m("a")'            => '`is export`',
    'proto m($) is export {*}; multi m(Int) is export { }; m("a")' => 'an exported proto',
    'multi m(Int) is default { }; m("a")'           => '`is default`',
    'multi m(Int) { }; m("a"); say &m.name'         => 'a reference `&m`',
    '{ multi m(Int) { }; m("a"); say &m.name }'     => 'a reference in a block' {
    my ($out, $err) = out .key;
    is $out, '', "{.value}: nothing runs";
    like $err, /'Calling m(Str) will never work with any of these multi signatures'/, "{.value}: the message";
}

is out('multi m(Int) is default { "i" }; multi m(Str) { "s" }; say m("a"), &m.name')[0],
    "ran\nsm\n", 'another candidate takes the call';
is out('proto m(|) {*}; multi m(Int) { }; sub o(Str $s) { "o" }; BEGIN &m.add_dispatchee(&o); say m("a")')[0],
    "ran\no\n", 'a candidate added at BEGIN time takes the call';
is out('multi m(Int) { "i" }; { multi m(Str) { "s" }; say m("a"), &m.name }')[0],
    "ran\nsm\n", 'a candidate of the block takes the call';
is out('multi m(Int) { "i" }; my &n = &m; say n(1)')[0], "ran\ni\n", 'a call that fits, by another name';

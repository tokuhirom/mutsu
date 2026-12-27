use v6;
use Test;

# The place under a warning names the frame it comes from: the block of a
# `.map`/`.grep`/`.first`/`.sort` and a `do` block are frames without a name,
# the expression of a `WhateverCode` is not a frame.

plan 14;

sub place(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    my $err = $proc.err.slurp(:close);
    $proc.out.slurp(:close);
    ($err.lines.first(/^ \s+ [in|at] /) // '').trim
}

is place('(1,).map({ warn "x"; $_ }).eager'), 'in block  at -e line 1', '.map with a block';
is place('(1,).map(-> $a { warn "x"; $a }).eager'), 'in block  at -e line 1', '.map with a pointy block';
is place('(1,).grep({ warn "x"; $_ }).eager'), 'in block  at -e line 1', '.grep';
is place('(1,).first({ warn "x"; $_ })'), 'in block  at -e line 1', '.first';
is place('(2, 1).sort({ warn "x"; $_ }).eager'), 'in block  at -e line 1', '.sort';
is place('sub f { (1,).map({ warn "x"; $_ }).eager }; f'), 'in block  at -e line 1', '.map in a sub';
is place('my $a = do { warn "x"; 1 }'), 'in block  at -e line 1', 'a do block';
is place('gather { warn "x"; take 1 }.eager'), 'in block  at -e line 1', 'a gather block';

is place('(1,).map(* + (warn "x")).eager'), 'in block <unit> at -e line 1', '.map with a WhateverCode';
is place("my &f = * + (warn 'x');\nf(1)"), 'in block <unit> at -e line 2', 'a WhateverCode warns where it is called';
is place('for 1 { warn "x" }'), 'in block <unit> at -e line 1', 'a for block that runs in place';
is place('(1,).map({ $_ }).eager; warn "x"'), 'in block <unit> at -e line 1', 'after the loop has ended';
is place('try { (1,).map({ die "q" }).eager }; warn "x"'), 'in block <unit> at -e line 1', 'after the loop has died';

sub names(&code) {
    try code;
    $!.backtrace.list.grep(!*.is-setting).map({ .subname || '-' }).join(',')
}
is names({ (1,).map({ die "x" }).eager }), '-,-,-,names,<unit>', 'the backtrace of an exception has the block, too';

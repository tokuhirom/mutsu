use Test;

# `return` in an EVAL returns from the routine its block is written in.
# Each row is a program and everything it prints, the errors included.

my @rows =
    ｢sub law(&c) { say c(1) }; law -> $ { my $r = try EVAL '{ return 5 }; 6'; !$r.defined && $!.defined }｣
        => ｢True
｣,
    ｢sub law(&c) { say c(1); 9 }; law { my $r = try { return 5; 6 }; $!.defined }｣
        => ｢True
｣,
    ｢sub f { EVAL 'return 5; 6'; 7 }; say f｣
        => ｢5
｣,
    ｢sub f { my &c = { EVAL 'return 5; 6'; 7 }; c(); 8 }; say f｣
        => ｢5
｣,
    ｢sub f { (1,2).map({ EVAL 'return 5; 6'; 7 }).eager; 8 }; say f｣
        => ｢5
｣,
    ｢sub g(&c) { c(); 9 }; sub f { g { EVAL 'return 5; 6'; 7 }; 8 }; say f｣
        => ｢5
｣,
    ｢sub f { EVAL '-> { return 5 }()'; 7 }; say f｣
        => ｢5
｣,
    ｢sub f { (1,2).grep({ EVAL 'return 5; 6'; 7 }).eager; 8 }; say f｣
        => ｢5
｣,
    ｢sub f { (gather { EVAL 'return 5; 6'; take 7 }).eager; 8 }; say f｣
        => ｢5
｣,
    ｢sub f { for 1,2 { EVAL 'return 5; 6' }; 8 }; say f｣
        => ｢5
｣,
    ｢sub f { (1,2).first({ EVAL 'return 5; 6' }); 8 }; say f｣
        => ｢5
｣,
    ｢sub f { (1,2).sort({ EVAL 'return 5; 6' }); 8 }; say f｣
        => ｢5
｣,
    ｢sub f { given 1 { EVAL 'return 5; 6' }; 8 }; say f｣
        => ｢5
｣,
    ｢sub f { my $x = do { EVAL 'return 5; 6' }; 8 }; say f｣
        => ｢5
｣,
    ｢sub f { try { EVAL 'return 5; 6' }; 8 }; say f｣
        => ｢5
｣,
    ｢class A { method m { (1,2).map({ EVAL 'return 5; 6' }).eager; 8 } }; say A.m｣
        => ｢5
｣,
;

plan +@rows;

for @rows {
    my $proc = run $*EXECUTABLE, '-e', .key, :merge;
    is $proc.out.slurp(:close), .value, .key;
}

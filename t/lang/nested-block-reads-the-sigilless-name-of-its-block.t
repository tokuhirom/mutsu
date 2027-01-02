use MONKEY;
use Test;
use lib 't/lib';
# A block in a block reads the sigilless name the outer block declares, not the file's (#26116).

# What the program prints.
sub output(Str $program) {
    my $printed = '';
    my $out = class { method print(*@parts) { $printed ~= @parts.join; True }; method flush { }; method nl-out { "\n" } }.new;
    { my $*OUT = $out; EVAL $program }
    $printed
}

my @cases = (
    Q｢my \K = 92; sub g { (1,).map({ my \K = 7; say (1,).map({ K.raku }).join }); say K.raku }; g()｣,
    Q｢my \K = 92; sub g { given 1 { (1,).map({ my \K = 7; say (1,).map({ (1,).map({ K.raku }) }).join }) }; say K.raku }; g()｣,
    Q｢my \K = 92; sub g { given 1 { (1,).map({ my \K = 7; say (1,).map({ say K; my &d = { K.raku }; d() }).join }) }; say K.raku }; g()｣,
    Q｢my \K = 92; sub g { given 1 { { my \K = 7; my &c = -> { K.raku }; say c() }; say K.raku } }; g()｣,
    Q｢my $k = 92; sub g { (1,).map({ my $k = 7; say (1,).map({ $k.raku }).join }); say $k.raku }; g()｣,
    Q｢constant K = 92; sub g { given 1 { (1,).map({ use BlockImportConstant; say (1,).map({ K.raku }).join }); say K.raku } }; g()｣,
    Q｢constant K = 92; sub g { given 1 { (1,).map({ use BlockImportConstant; say (1,).map({ (1,).map({ K.raku }) }).join }); say K.raku } }; g()｣,
    Q｢constant K = 92; sub g { (1,).map({ do { use BlockImportConstant; say (1,).map({ K.raku }).join } }); say K.raku }; g()｣,
);
my @expected = (
    "7\n92\n",
    "7\n92\n",
    "7\n7\n92\n",
    "7\n92\n",
    "7\n92\n",
    "605\n92\n",
    "605\n92\n",
    "605\n92\n",
);

plan +@cases;
for @cases Z @expected -> ($program, $expected) {
    is output($program), $expected, $program.substr(0, 90);
}

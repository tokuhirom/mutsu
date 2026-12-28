use Test;

# Body traits run at their own positions (#23411).
plan 6;

my @seen;
BEGIN @seen = ();
multi trait_mod:<is>(Mu:U $type, :$record!) {
    @seen.push: $record ~~ Bool ?? $type.^name !! $record;
}
multi trait_mod:<is>(Routine $r, :$record!) {
    @seen.push: $record ~~ Bool ?? $r.^name !! $record;
}

for ^2 {
    my class C is record {
        BEGIN @seen.push: 'a';
        also is record;
        BEGIN @seen.push: 'b';
    }
}

sub unused {
    my class D is record('header') {
        BEGIN @seen.push: 'before';
        also is record('first');
        BEGIN @seen.push: 'between';
        also is record('second');
        BEGIN @seen.push: 'after';
    }
}

sub single {
    also is record;
    BEGIN @seen.push: 'later';
    5
}
sub several is record('sub header') {
    BEGIN @seen.push: '1';
    also is record('one');
    my $n = BEGIN { @seen.push: '2'; 7 };
    also is record('two');
    BEGIN @seen.push: '3';
    $n
}

is single() + several(), 12, 'the routines still have their values';
is @seen[0..3].join('|'), 'C|a|C|b', 'a lexical class in a loop';
is @seen[4..9].join('|'), 'header|before|first|between|second|after',
    'the arguments of repeated class traits stay in order';
is @seen[10..11].join('|'), 'Sub|later', 'also is in a routine precedes its next BEGIN';
is @seen[12..*].join('|'), '1|one|2|two|3|sub header',
    'a routine applies its body traits in order and its header traits last';

# Observe output from the very start, including any early registration.
my $code = 'multi trait_mod:<is>(Routine $r, :$t!) { say $t }; '
    ~ 'sub f is t("header") { BEGIN say "a"; also is t("first"); '
    ~ 'BEGIN say "b"; also is t("second"); BEGIN say "c" }; BEGIN say "end"';
my $proc = run $*EXECUTABLE, '-e', $code, :out;
is $proc.out.slurp(:close), "a\nfirst\nb\nsecond\nc\nheader\nend\n",
    'hoisting the routine does not run its BEGINs a second time';

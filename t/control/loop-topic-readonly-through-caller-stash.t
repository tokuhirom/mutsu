use Test;

# A block that reads the topic of the `for` loop it was created in sees that
# topic as readonly as it is there, whoever runs it -- even a routine that
# reads a pseudo-stash (`CALLER::`, `OUTER::`) and so has its own `$_`, as
# Test's `throws-like` does (#21216).

plan 7;

sub r($s is rw) { $s = "R" }
sub via-caller($code) { my $c = CALLER::; $code() }
sub via-outer($code)  { my $c = OUTER::;  $code() }
sub after-caller($code) { my $r = $code(); my $c = CALLER::; $r }

for (1,) {
    is via-caller({ $_.VAR.^name }), 'Int', 'through CALLER::, the loop topic is its value';
    is via-outer({ $_.VAR.^name }), 'Int', 'through OUTER::, likewise';
    is after-caller({ $_.VAR.^name }), 'Int', 'a CALLER:: read after the call does not matter';
    throws-like { via-caller({ r($_) }) }, X::Parameter::RW,
        'an is rw parameter refuses it through CALLER::';
}

for (1, 2) {
    throws-like { r($_) }, X::Parameter::RW, "throws-like sees loop topic $_ as readonly";
}

my @a = 1, 2;
for @a { via-caller({ $_ = 9 }) }
is-deeply @a, [9, 9], 'an Array element topic stays writable through CALLER::';

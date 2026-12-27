use Test;

# A Junction as the format of `sprintf` / `printf` is formatted once for each
# eigenstate, also when an eigenstate is a Junction itself.

plan 6;

my $both = all('%s', any('a%s', 'b%s'));
my $made = sprintf($both, 3);
isa-ok $made, Junction, 'sprintf answers a junction';
is $made.gist, 'all(3, any(a3, b3))', 'with the junction in its place';
is sprintf(all('a', any('b', 'c'))).gist, 'all(a, any(b, c))', 'without arguments';

sub written(&code) {
    my $text = '';
    my $*OUT = class { method print(*@parts) { $text ~= @parts.join; True } }.new;
    code;
    $text
}
is written({ printf($both, 3) }), '3a3b3', 'printf writes each, in order';

my $file = $*TMPDIR.add("printf-nested-junction-$*PID");
LEAVE $file.unlink;
given $file.open(:w) {
    .printf($both, 3);
    .printf(any('<%s>', '[%s]'), 1);
    .close;
}
is $file.slurp, '3a3b3<1>[1]', 'the method of a handle does the same';
throws-like { $*ERR.printf(any('%s', '%d')) }, X::Str::Sprintf::Directives::Count,
    'a format that lacks its argument is refused';

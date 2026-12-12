use Test;

# A hash element store keyed by an unhandled Failure throws the Failure's
# exception before anything is stored: `postcircumfix:<{ }>` coerces the key
# with `.Str` (#21295). Reads, `:exists` and `:delete` already did.

plan 9;

my %h;
throws-like { %h{Failure.new('boom')} = 5 }, X::AdHoc, message => 'boom',
    'assigning to a Failure key throws';
throws-like { %h{Failure.new('boom')} := 5 }, X::AdHoc, message => 'boom',
    'binding to a Failure key throws';
throws-like { %h{Failure.new('boom')}++ }, X::AdHoc, message => 'boom',
    'postfix ++ on a Failure key throws';
throws-like { ++%h{Failure.new('boom')} }, X::AdHoc, message => 'boom',
    'prefix ++ on a Failure key throws';
throws-like { %h{Failure.new('boom')} += 2 }, X::AdHoc, message => 'boom',
    'a compound assignment on a Failure key throws';
is %h.elems, 0, 'nothing was stored';

sub in-sub {
    my %g;
    my $f = Failure.new('in sub');
    try { %g{$f} = 1 };
    ($!.message, %g.elems)
}
is-deeply in-sub(), ('in sub', 0), 'a routine local hash throws as well';

my %k;
my $handled = Failure.new('ok');
$handled.so;
%k{$handled} = 3;
is %k.elems, 1, 'a handled Failure key stores';
ok %k{$handled}:exists, '... under the key its read uses';

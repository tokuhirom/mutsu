use Test;

# A hash subscript whose key is an unhandled Failure throws the Failure's
# exception on every read form, including a block's tail statement and a
# `:=` of the element, which read through the deferred element container
# (#21140). A handled Failure keys by its `.Str`.

plan 5;

my %h;
# Throwing a Failure's exception handles it, so each check takes its own.
sub boom { Failure.new("boom") }

throws-like { my $f = boom; my $code = { %h{$f} }; $code(); 1 }, X::AdHoc, message => 'boom',
    'a block tail subscript throws';
throws-like { my $f = boom; my $c := { %h{$f} }(); 1 }, X::AdHoc, message => 'boom',
    'a := of the tail subscript throws';
throws-like { my $f = boom; my $x = %h{$f}; 1 }, X::AdHoc, message => 'boom',
    'a plain read still throws';
is-deeply %h, {}, 'nothing was vivified';

my $g = Failure.new("boom");
$g.so;
is-deeply { %h{$g} }(), Any, 'a handled Failure key reads the entry';

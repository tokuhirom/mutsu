use Test;

plan 8;

# A key left without a value in Hash.push / Hash.append is dropped with a
# resumable `Trailing item in Hash.push` warning (#21718).

sub warned(&code) {
    my @w;
    code();
    CONTROL { when CX::Warn { @w.push: .message; .resume } }
    @w
}

my %m = a => 1;
is-deeply warned({ %m.push: 'b' }), ['Trailing item in Hash.push'], 'push warns on a lone key';
is-deeply %m, {a => 1}, '... and drops it';

my %n;
is-deeply warned({ %n.push: 'b', 2, 'c' }), ['Trailing item in Hash.push'], 'push warns on a trailing key';
is-deeply %n, {b => 2}, '... keeping the complete pairs';

my %o;
is-deeply warned({ %o.append: 'b' }), ['Trailing item in Hash.append'], 'append warns too';

my Int %t;
is-deeply warned({ %t.push: 'q' }), ['Trailing item in Hash[Int].push'], 'a typed hash names its type';

my %k{Any};
is-deeply warned({ %k.push: 1 }), ['Trailing item in Hash[Any,Any].push'], 'an object hash names both types';

my %p;
is-deeply warned({ %p.push: 'x', 1, (y => 2) }), [], 'complete pairs do not warn';

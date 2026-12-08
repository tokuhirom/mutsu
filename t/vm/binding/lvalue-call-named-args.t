use Test;

# Assigning to an `is rw` routine call that also takes named arguments passes
# those as NAMED arguments, not as extra positionals (Auth::SASL's
# `$session.state('step', :default(0)) = 1`, found by the REA-only ecosystem
# sweep).

plan 5;

class Session {
    has %!state;
    method state(Str:D $var, :$default) is rw {
        %!state{$var} //= $default with $default;
        return-rw %!state{$var};
    }
}
my $s = Session.new;
$s.state('step', :default(0)) = 1;
is $s.state('step'), 1, 'method lvalue with a colonpair named argument';
$s.state('other', default => 5)++;
is $s.state('other'), 6, 'method lvalue increment with a fat-arrow named argument';

my %h;
sub slot($k, :$d) is rw { %h{$k} //= $d with $d; return-rw %h{$k} }
slot('a', :d(0)) = 3;
is %h<a>, 3, 'sub lvalue with a named argument';

class Keyed {
    has %!s;
    method at($p) is rw { return-rw %!s{$p.key} }
}
my $k = Keyed.new;
$k.at((a => 1)) = 7;
is $k.at((a => 1)), 7, 'a parenthesized pair stays positional';
is $s.state('fresh', :default(4)), 4, 'the same method read as an rvalue';

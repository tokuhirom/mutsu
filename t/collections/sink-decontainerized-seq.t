use Test;

# A statement whose value is a `Seq` with its container stripped is sunk,
# which pulls the Seq's iterator, even when the Seq sits in a scalar that
# itemized it (#21448). The itemized Seq itself is not sunk.

plan 9;

class Counter does Iterator {
    has $.pulled is rw = 0;
    method pull-one { ++$!pulled > 3 ?? IterationEnd !! $!pulled }
}

sub pulled(&statement) {
    my $it = Counter.new;
    my $s = Seq.new($it);
    statement($s);
    $it.pulled
}

is pulled(-> $s { $s.Seq; 1 }), 4, '$s.Seq; sinks the Seq it answers';
is pulled(-> $s { $s.Seq(); 1 }), 4, '$s.Seq(); with empty parens too';
is pulled(-> $s { $s.Seq.Seq; 1 }), 4, 'a chain of .Seq calls';
is pulled(-> $s { $s.Seq if True; 1 }), 4, 'under a statement modifier';
is pulled(-> $s { $s<>; 1 }), 4, '$s<>; sinks the decontainerized Seq';

{
    my $it = Counter.new;
    my $s = Seq.new($it);
    $s.Seq;
    is $it.pulled, 4, 'a top-level `my $s` statement';
}

is pulled(-> $s { $s; 1 }), 0, 'the itemized $s itself is not sunk';
is pulled(-> $s { my $t = $s.Seq; 1 }), 0, 'an assigned .Seq is not sunk';

class Holder { has $.s; method get { $!s } }
is pulled(-> $s { Holder.new(:$s).get; 1 }), 0,
    'a method handing back its attribute container is not sunk';

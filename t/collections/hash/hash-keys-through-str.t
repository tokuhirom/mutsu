use Test;

# https://github.com/tokuhirom/mutsu/issues/24604
# Every key of a plain hash is named by its `.Str`: the keys of a slice and of
# an initializer as well as `%h{$obj}`.

class O { method Str { "k" } }
class E { method Str { die "x" } }
role R { method Str { "r" } }

plan 40;

is-deeply do { my %h; %h{O.new, "a"} = 1, 2; %h }, {k=>1,a=>2}, '%h{O.new, "a"} = 1, 2';
is-deeply do { my %h = O.new => 1; %h }, {k=>1}, 'my %h = O.new => 1';
is-deeply do { my %h = O.new, 1; %h }, {k=>1}, 'my %h = O.new, 1';
is-deeply do { state %h = O.new => 1; %h }, {k=>1}, 'state %h';
is-deeply do { my Int %h = O.new => 1; %h.Map.Hash }, {k=>1}, 'a typed hash';
is-deeply do { {O.new => 1} }, {k=>1}, '{ }';
is-deeply do { (O.new => 1).hash }, {k=>1}, '.hash';
is-deeply do { (O.new => 1, b => 2).Hash }, {k=>1,b=>2}, '.Hash of a list';
is-deeply do { %(O.new => 1) }, {k=>1}, '%( )';
is-deeply do { Hash.new((O.new => 1)) }, {k=>1}, 'Hash.new';
is-deeply do { Map.new((O.new => 1)).Hash }, {k=>1}, 'Map.new';
is-deeply do { (O.new => 1).Map.Hash }, {k=>1}, '.Map';
is-deeply do { my %h; %h.push: (O.new => 1); %h }, {k=>1}, '.push';
is-deeply do { my %h; %h.append: (O.new => 1); %h }, {k=>1}, '.append';
is-deeply do { class A { has %.h = O.new => 1 }; A.new.h }, {k=>1}, 'an attribute';
is-deeply do { my %h = k => 1, a => 2; %h{O.new, "a"} }, (1,2), 'reading a slice';
is-deeply do { my %h = k => 1; my @k = O.new, "k"; %h{@k} }, (1,1), 'a slice by an array of keys';
is-deeply do { my %h = k => 1; %h{|(O.new, "k")} }, (1,1), 'a slice by a Slip';
is-deeply do { my %h = k => 1; %h{gather { take O.new }} }, (1,), 'a slice by a gather';
is-deeply do { my %h = k => 1; %h{O.new, "a"}:exists }, (True,False), ':exists';
is-deeply do { my %h = k => 1, a => 2; %h{O.new, "a"}:delete; %h }, {}, ':delete';
is-deeply do { my %h = k => 1, a => 2; %h{O.new, "a"} »+=» 1; %h }, {k=>2,a=>3}, 'a hyper assignment';
is-deeply do { my %h; (%h{O.new}, %h<a>) = 1, 2; %h }, {k=>1,a=>2}, 'a list of elements';
is-deeply do { my %h; %h{(O.new, "a"), "b"} = 1, 2; %h }, {"k a"=>1,b=>2}, 'a list among the keys';
is-deeply do { my %h; %h{O.new, "a"} := 1, 2; %h.map({ .key => .value.self }).Hash }, {k=>1,a=>2}, ':=';
is-deeply do { my %h; %h{O.new}.push(2); %h }, {k=>[2]}, 'a method that vivifies';
is-deeply do { my %h; %h{O.new; "a"} = 1; %h{O.new; "a"}.head }, 1, 'two dimensions';
is-deeply do { my %h; %h<q>{O.new}<r> = 2; %h }, {q=>{k=>{r=>2}}}, 'three subscripts';
is-deeply do { my $h; $h{O.new, "a"} = 1, 2; $h.self }, {k=>1,a=>2}, 'an undefined scalar';
is-deeply do { my %o{Any} = O.new => 1; my %h = %o; %h }, {k=>1}, 'an object hash assigned to a plain one';
is-deeply do { my %h; %h{(5 but R), "a"} = 1, 2; %h }, {r=>1,a=>2}, 'a role with a Str';
is-deeply do { my %h; %h{O, "a"} = 1, 2; %h }, {k=>1,a=>2}, 'a type object with a Str';
is-deeply do { my $o = O.new; my %h{Any}; %h{$o, "a"} = 1, 2; %h{$o} }, 1, 'an object hash keeps its keys';
is-deeply do { my $o = O.new; my %h{Any}; %h{$o; "a"} = 5; %h{$o}<a> }, 5, '... at two dimensions';
is-deeply do { my %h; (try { %h{E.new, "a"} = 1, 2; 1 }) // $!.message }, "x", 'a Str that dies';
is-deeply do { (try { my %h = E.new => 1; 1 }) // $!.message }, "x", '... in an initializer';

sub warned(&c) { my $w = 0; { c(); CONTROL { when CX::Warn { $w++; .resume } } }; $w }
is warned({ my %h; %h{Any, "a"} = 1, 2 }), 1, 'a type object in a slice warns';
is warned({ my %h = (Any) => 1 }), 1, 'a type object in an initializer warns';
is warned({ my %h; %h{&say, "a"} = 1, 2 }), 1, 'code in a slice warns';
is warned({ my %h = &say => 1 }), 1, 'code in an initializer warns';

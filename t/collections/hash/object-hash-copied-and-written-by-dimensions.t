use Test;

plan 18;

# The keys of an object hash are the objects: in a store through several dimensions, and in the plain Hash that a copy makes.

is do { my %a{Int}=1=>2; sub f(%h is copy) { %h<q>=2; %h.keys.sort }; (f(%a)).gist }, '(1 q)',
    'my %a{Int}=1=>2; sub f(%h is copy) { %h<q>=2; %h.keys.sort }';
is do { my %a{Any}=1=>2; sub f(%h is copy) { %h{1}=0; %h<1>=3; %h }; join("", (f(%a), %a,).map(*.gist)) }, '{1 => 3}{1 => 2}',
    'my %a{Any}=1=>2; sub f(%h is copy) { %h{1}=0; %h<1>=3; %h }';
is do { my %a{Any}=1=>{a=>1},2=>{a=>2}; for %a{*;"a"} { $_++ }; join("", (%a{1}, %a{2},).map(*.gist)) }, '{a => 2}{a => 3}',
    'my %a{Any}=1=>{a=>1},2=>{a=>2}; for %a{*;"a"} { $_++ }';
is do { my %a{Any} = 1 => {x=>1}, 0 => {x=>3}; %a{*;"x"} = 7,7; (%a.sort(*.key)).gist }, '(0 => {x => 7} 1 => {x => 7})',
    'my %a{Any} = 1 => {x=>1}, 0 => {x=>3}; %a{*;"x"} = 7,7';
is do { my %a{Any} = 1 => {x=>1}, 0 => {x=>3}; %a{*;*} = 7,7; (%a.sort(*.key)).gist }, '(0 => {x => 7} 1 => {x => 7})',
    'my %a{Any} = 1 => {x=>1}, 0 => {x=>3}; %a{*;*} = 7,7';
is do { my %a{Any} = 1 => {x=>{y=>1}}; %a{*;*;"y"} = 7; (%a).gist }, '{1 => {x => {y => 7}}}',
    'my %a{Any} = 1 => {x=>{y=>1}}; %a{*;*;"y"} = 7';
is do { my %a{Any} = 1 => {x=>{y=>1}}; %a{1;*;"y"} = 7; (%a).gist }, '{1 => {x => {y => 7}}}',
    'my %a{Any} = 1 => {x=>{y=>1}}; %a{1;*;"y"} = 7';
is do { my %a{Any} = 1 => 2; sub f(%h is copy) { %h.keys[0].^name }; (f(%a)).gist }, 'Str',
    'my %a{Any} = 1 => 2; sub f(%h is copy) { %h.keys[0].^name }';
is do { my %a{Any} = 1 => 2; sub f(%h) { %h.keys[0].^name }; (f(%a)).gist }, 'Int',
    'my %a{Any} = 1 => 2; sub f(%h) { %h.keys[0].^name }';
is do { my %a{Any} = 1 => 2; my &f = -> %h is copy { %h<1> = 5; %h.elems }; join("", (f(%a), %a,).map(*.gist)) }, '1{1 => 2}',
    'my %a{Any} = 1 => 2; my &f = -> %h is copy { %h<1> = 5; %h.elems }';
is do { my %a{Any} = 1 => 2; sub f(:%h is copy) { %h<1> = 5; %h.elems }; join("", (f(h => %a), %a,).map(*.gist)) }, '1{1 => 2}',
    'my %a{Any} = 1 => 2; sub f(:%h is copy) { %h<1> = 5; %h.elems }';
is do { my %a{Any} = 1 => 2; my $o = class { method f(%h is copy) { %h<1> = 5; %h.elems } }.new; join("", ($o.f(%a), %a,).map(*.gist)) }, '1{1 => 2}',
    'my %a{Any} = 1 => 2; my $o = class { method f(%h is copy) { %h<1> = 5; %h.elems } }.new';
is do { my %a{Any} = 1 => 2; for %a, %a -> %h is copy { %h<1>++; %a{2} = %h.elems }; (%a.sort(*.key)).gist }, '(1 => 2 2 => 2)',
    'my %a{Any} = 1 => 2; for %a, %a -> %h is copy { %h<1>++; %a{2} = %h.elems }';
is do { my %a{Any} = 1 => 2, "1" => 3; sub f(%h is copy) { %h.elems }; (f(%a)).gist }, '1',
    'my %a{Any} = 1 => 2, "1" => 3; sub f(%h is copy) { %h.elems }';
is do { my Int %a{Int} = 1 => 2; sub f(%h is copy) { %h<x> = "s"; %h.sort }; join("", (f(%a), %a,).map(*.gist)) }, '(1 => 2 x => s){1 => 2}',
    'my Int %a{Int} = 1 => 2; sub f(%h is copy) { %h<x> = "s"; %h.sort }';
is do { my %a{Any} = 1 => 2; sub f(%h is copy) { %h{1}:exists }; join("", (f(%a), f({1=>2}),).map(*.gist)) }, 'TrueTrue',
    'my %a{Any} = 1 => 2; sub f(%h is copy) { %h{1}:exists }';
is do { my %a := :{ 1 => 2 }; sub f(%h is copy) { %h.raku }; (f(%a)).gist }, '{"1" => 2}',
    'my %a := :{ 1 => 2 }; sub f(%h is copy) { %h.raku }';
is do { my %a{Any} = 1 => 2; sub f(%h is copy) { my %g = %h; %g<1> }; (f(%a)).gist }, '2',
    'my %a{Any} = 1 => 2; sub f(%h is copy) { my %g = %h; %g<1> }';

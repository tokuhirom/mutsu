use v6.e.PREVIEW;
use Test;

# A `;` subscript below a level that does not exist answers one `Any` per
# selected leaf and leaves the container alone, and `||` spreads a list over
# the dimensions with every adverb.

plan 176;

{
    my @a=[1,2],; sub f(\l){ l[1]=9 };
    is (f(@a[0,3;1])).raku, '9', 'my @a=[1,2],; sub f(l){ l[1]=9 }; f(@a[0,3;1])';
    is (@a).raku, '[[1, 2], Any, Any, [Any, 9]]', '... and the container afterwards';
}
{
    my @a=[1,2],; sub f(\l){ l.raku };
    is (f(@a[0,3;1])).raku, '"(2, Any)"', 'my @a=[1,2],; sub f(l){ l.raku }; f(@a[0,3;1])';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (do { for @a[0,3;1] { $_ = 5 }; 1 }).raku, '1', 'my @a=[1,2],; do { for @a[0,3;1] { $_ = 5 }; 1 }';
    is (@a).raku, '[[1, 5], Any, Any, [Any, 5]]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (do { for @a[0,3;1] { .so }; 1 }).raku, '1', 'my @a=[1,2],; do { for @a[0,3;1] { .so }; 1 }';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (do { for @a[0,3;0,1] { .so }; 1 }).raku, '1', 'my @a=[1,2],; do { for @a[0,3;0,1] { .so }; 1 }';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (@a[0,3;0,1].elems).raku, '4', 'my @a=[1,2],; @a[0,3;0,1].elems';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[0,3;0,1])).raku, '(1, 2, Any, Any)', 'my @a=[1,2],; (@a[0,3;0,1])';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[0,3;*])).raku, '(1, 2, Any)', 'my @a=[1,2],; (@a[0,3;*])';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[0,3;0,1;0])).raku, '(1, 2, Any, Any)', 'my @a=[1,2],; (@a[0,3;0,1;0])';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[3;0,1])).raku, '(Any, Any)', 'my @a=[1,2],; (@a[3;0,1])';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[3,4;0;0,1])).raku, '(Any, Any, Any, Any)', 'my @a=[1,2],; (@a[3,4;0;0,1])';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[3;*])).raku, '(Any,)', 'my @a=[1,2],; (@a[3;*])';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[0,3;0,1]:k)).raku, '((0, 0), (0, 1))', 'my @a=[1,2],; (@a[0,3;0,1]:k)';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[0,3;0,1]:!k)).raku, '(1, 2, Any, Any)', 'my @a=[1,2],; (@a[0,3;0,1]:!k)';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[0,3;0,1]:exists)).raku, '(Bool::True, Bool::True, Bool::False, Bool::False)', 'my @a=[1,2],; (@a[0,3;0,1]:exists)';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[0,3;*]:exists)).raku, '(Bool::True, Bool::True, Bool::False)', 'my @a=[1,2],; (@a[0,3;*]:exists)';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[3;0,1]:!v)).raku, '(Any, Any)', 'my @a=[1,2],; (@a[3;0,1]:!v)';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is ((@a[3;0,1]:delete)).raku, '(Nil, Nil)', 'my @a=[1,2],; (@a[3;0,1]:delete)';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],; sub f(\l){ $_=7 for l };
    is (do { f(@a[0,3;0,1]); 1 }).raku, '1', 'my @a=[1,2],; sub f(l){ $_=7 for l }; do { f(@a[0,3;0,1]); 1 }';
    is (@a).raku, '[[7, 7], Any, Any, [7, 7]]', '... and the container afterwards';
}
{
    my @a=[1,2],; sub f(\l){ $_=7 for l };
    is (do { f(@a[0,3;1]); 1 }).raku, '1', 'my @a=[1,2],; sub f(l){ $_=7 for l }; do { f(@a[0,3;1]); 1 }';
    is (@a).raku, '[[1, 7], Any, Any, [Any, 7]]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (do { my \x := @a[0,3;1]; x.raku }).raku, '"(2, Any)"', 'my @a=[1,2],; do { my x := @a[0,3;1]; x.raku }';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (do { my \x := @a[0,3;1]; x[1]=5; 1 }).raku, '1', 'my @a=[1,2],; do { my x := @a[0,3;1]; x[1]=5; 1 }';
    is (@a).raku, '[[1, 2], Any, Any, [Any, 5]]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (do { @a[0,3;1].raku; 1 }).raku, '1', 'my @a=[1,2],; do { @a[0,3;1].raku; 1 }';
    is (@a).raku, '[[1, 2],]', '... and the container afterwards';
}
{
    my @a=[1,2],;
    is (do { @a[0,3;1] »=» 4; 1 }).raku, '1', 'my @a=[1,2],; do { @a[0,3;1] »=» 4; 1 }';
    is (@a).raku, '[[1, 4], Any, Any, [Any, 4]]', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"a","z";"b","c"})).raku, '(1, Any, Any, Any)', 'my %h=a=>{b=>1}; (%h{"a","z";"b","c"})';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"z";"b","c"})).raku, '(Any, Any)', 'my %h=a=>{b=>1}; (%h{"z";"b","c"})';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"z";*})).raku, '()', 'my %h=a=>{b=>1}; (%h{"z";*})';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"z";"b";"c","d"})).raku, '(Any, Any)', 'my %h=a=>{b=>1}; (%h{"z";"b";"c","d"})';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"z","a";"c";*})).raku, '()', 'my %h=a=>{b=>1}; (%h{"z","a";"c";*})';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"a";"b","c";*}).elems).raku, '1', 'my %h=a=>{b=>1}; (%h{"a";"b","c";*}).elems';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"a";"c";*}:exists)).raku, '()', 'my %h=a=>{b=>1}; (%h{"a";"c";*}:exists)';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"a";"c","b";"x","y"}:exists)).raku, '(Bool::False, Bool::False, Bool::False, Bool::False)', 'my %h=a=>{b=>1}; (%h{"a";"c","b";"x","y"}:exists)';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"z";"b","c"}:!v)).raku, '(Any, Any)', 'my %h=a=>{b=>1}; (%h{"z";"b","c"}:!v)';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"z","a";*}:!k)).raku, '(1,)', 'my %h=a=>{b=>1}; (%h{"z","a";*}:!k)';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>1};
    is ((%h{"z","a";*}:kv)).raku, '(("a", "b"), 1)', 'my %h=a=>{b=>1}; (%h{"z","a";*}:kv)';
    is (%h).raku, '{:a(${:b(1)})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}).raku, '1', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:exists).raku, 'Bool::True', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:exists';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:delete).raku, '1', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:delete';
    is (%t).raku, '{:b(${:c(${})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:k).raku, '("b", "c", "c")', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:k';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:kv).raku, '(("b", "c", "c"), 1)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:kv';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:p).raku, '("b", "c", "c") => 1', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:p';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","q","c";
    is (%t{||@p}:exists).raku, 'Bool::False', 'my %t=b=>{c=>{c=>1}}; my @p="b","q","c"; %t{||@p}:exists';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","d";
    is ((%t{||@p} = 5)).raku, '5', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","d"; (%t{||@p} = 5)';
    is (%t).raku, '{:b(${:c(${:c(1), :d(5)})})}', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[||@p]).raku, '2', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[||@p]';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[||@p]:exists).raku, 'Bool::True', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[||@p]:exists';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[||@p]:kv).raku, '((0, 1, 0), 2)', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[||@p]:kv';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|| <b c>}).raku, '${:c(1)}', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|| <b c>}';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my @a=1,2,3; my @i=0,2;
    is (@a[||@i]:kv).raku, '()', 'my @a=1,2,3; my @i=0,2; @a[||@i]:kv';
    is (@a).raku, '[1, 2, 3]', '... and the container afterwards';
}
{
    my @a=[1,2],[3,4]; my @i=1,0;
    is (@a[||@i]:!exists).raku, 'Bool::False', 'my @a=[1,2],[3,4]; my @i=1,0; @a[||@i]:!exists';
    is (@a).raku, '[[1, 2], [3, 4]]', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:kv)).raku, '(("a", "b"), {:c(1)})', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:kv)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:v)).raku, '{:c(1)}', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:v)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:p)).raku, '("a", "b") => ${:c(1)}', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:p)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:!v)).raku, '${:c(1)}', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:!v)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";*}:v)).raku, '({:c(1)},)', 'my %h=a=>{b=>{c=>1}}; (%h{"a";*}:v)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";*}:kv)).raku, '(("a", "b"), {:c(1)})', 'my %h=a=>{b=>{c=>1}}; (%h{"a";*}:kv)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";*}:p)).raku, '(("a", "b") => ${:c(1)},)', 'my %h=a=>{b=>{c=>1}}; (%h{"a";*}:p)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:delete)).raku, '${:c(1)}', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:delete)';
    is (%h).raku, '{:a(${})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:delete:v)).raku, '${:c(1)}', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:delete:v)';
    is (%h).raku, '{:a(${})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";"b"}:v)).raku, '[1, 2]', 'my %h=a=>{b=>[1,2]}; (%h{"a";"b"}:v)';
    is (%h).raku, '{:a(${:b($[1, 2])})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";"b"}:kv)).raku, '(("a", "b"), [1, 2])', 'my %h=a=>{b=>[1,2]}; (%h{"a";"b"}:kv)';
    is (%h).raku, '{:a(${:b($[1, 2])})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";"b"}:p)).raku, '("a", "b") => $[1, 2]', 'my %h=a=>{b=>[1,2]}; (%h{"a";"b"}:p)';
    is (%h).raku, '{:a(${:b($[1, 2])})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";*}:v)).raku, '([1, 2],)', 'my %h=a=>{b=>[1,2]}; (%h{"a";*}:v)';
    is (%h).raku, '{:a(${:b($[1, 2])})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";*}:!v)).raku, '([1, 2],)', 'my %h=a=>{b=>[1,2]}; (%h{"a";*}:!v)';
    is (%h).raku, '{:a(${:b($[1, 2])})}', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;1]:v)).raku, '(2, 3)', 'my @a=[1,[2,3]],; (@a[0;1]:v)';
    is (@a).raku, '[[1, [2, 3]],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;1]:kv)).raku, '((0, 1), (2, 3))', 'my @a=[1,[2,3]],; (@a[0;1]:kv)';
    is (@a).raku, '[[1, [2, 3]],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;1]:p)).raku, '(0, 1) => (2, 3)', 'my @a=[1,[2,3]],; (@a[0;1]:p)';
    is (@a).raku, '[[1, [2, 3]],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;*]:v)).raku, '(1, (2, 3))', 'my @a=[1,[2,3]],; (@a[0;*]:v)';
    is (@a).raku, '[[1, [2, 3]],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;*]:p)).raku, '((0, 0) => 1, (0, 1) => (2, 3))', 'my @a=[1,[2,3]],; (@a[0;*]:p)';
    is (@a).raku, '[[1, [2, 3]],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;*]:!v)).raku, '(1, $[2, 3])', 'my @a=[1,[2,3]],; (@a[0;*]:!v)';
    is (@a).raku, '[[1, [2, 3]],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;1]:delete)).raku, '(2, 3)', 'my @a=[1,[2,3]],; (@a[0;1]:delete)';
    is (@a).raku, '[[1],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;*]:delete)).raku, '(1, (2, 3))', 'my @a=[1,[2,3]],; (@a[0;*]:delete)';
    is (@a).raku, '[[],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;
    is ((@a[0;1])).raku, '$[2, 3]', 'my @a=[1,[2,3]],; (@a[0;1])';
    is (@a).raku, '[[1, [2, 3]],]', '... and the container afterwards';
}
{
    my @a=[1,{:a}],;;
    is ((@a[0;1]:v)).raku, '{:a(Bool::True)}', 'my @a=[1,{:a}],;; (@a[0;1]:v)';
    is (@a).raku, '[[1, {:a(Bool::True)}],]', '... and the container afterwards';
}
{
    my @a=[1,{:a}],;;
    is ((@a[0;*]:v)).raku, '(1, {:a(Bool::True)})', 'my @a=[1,{:a}],;; (@a[0;*]:v)';
    is (@a).raku, '[[1, {:a(Bool::True)}],]', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";"b"}:delete:v)).raku, '$[1, 2]', 'my %h=a=>{b=>[1,2]}; (%h{"a";"b"}:delete:v)';
    is (%h).raku, '{:a(${})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";*}:delete:v)).raku, '($[1, 2],)', 'my %h=a=>{b=>[1,2]}; (%h{"a";*}:delete:v)';
    is (%h).raku, '{:a(${})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>[1,2]};
    is ((%h{"a";*}:delete:kv)).raku, '(("a", "b"), $[1, 2])', 'my %h=a=>{b=>[1,2]}; (%h{"a";*}:delete:kv)';
    is (%h).raku, '{:a(${})}', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;;
    is ((@a[0;1]:delete:v)).raku, '(2, 3)', 'my @a=[1,[2,3]],;; (@a[0;1]:delete:v)';
    is (@a).raku, '[[1],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;;
    is ((@a[0;*]:delete:v)).raku, '(1, (2, 3))', 'my @a=[1,[2,3]],;; (@a[0;*]:delete:v)';
    is (@a).raku, '[[],]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],;;
    is ((@a[0;1]:delete:kv)).raku, '((0, 1), (2, 3))', 'my @a=[1,[2,3]],;; (@a[0;1]:delete:kv)';
    is (@a).raku, '[[1],]', '... and the container afterwards';
}
{
    my @a=[1,2],[3,[4,5]];
    is (@a[1;1]:!k).raku, '$[4, 5]', 'my @a=[1,2],[3,[4,5]]; @a[1;1]:!k';
    is (@a).raku, '[[1, 2], [3, [4, 5]]]', '... and the container afterwards';
}
{
    my @a=[1,2],[3,[4,5]];
    is (@a[1;*]:!v).raku, '(3, $[4, 5])', 'my @a=[1,2],[3,[4,5]]; @a[1;*]:!v';
    is (@a).raku, '[[1, 2], [3, [4, 5]]]', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:kv)).raku, '(("a", "b"), {:c(1)})', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:kv)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:v)).raku, '{:c(1)}', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:v)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %h=a=>{b=>{c=>1}};
    is ((%h{"a";"b"}:!v)).raku, '${:c(1)}', 'my %h=a=>{b=>{c=>1}}; (%h{"a";"b"}:!v)';
    is (%h).raku, '{:a(${:b(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}};
    is (%t{**}).raku, '(1,).Seq', 'my %t=b=>{c=>{c=>1}}; %t{**}';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}};
    is (%t{**}:deepk).raku, '(["b", "c", "c"],).Seq', 'my %t=b=>{c=>{c=>1}}; %t{**}:deepk';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}};
    is (%t{**}:deepkv).raku, '(["b", "c", "c"], 1).Seq', 'my %t=b=>{c=>{c=>1}}; %t{**}:deepkv';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}

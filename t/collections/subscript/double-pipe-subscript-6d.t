use v6.d;
use Test;

# Before 6.e `||@keys` in a subscript is `|` twice: the slip of the list, so the
# subscript is a plain slice.

plan 56;

{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}).raku, '(${:c(${:c(1)})}, Any, Any)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:exists).raku, '(Bool::True, Bool::False, Bool::False)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:exists';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:delete).raku, '(${:c(${:c(1)})}, Any, Any)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:delete';
    is (%t).raku, '{}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:k).raku, '("b",)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:k';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:kv).raku, '("b", ${:c(${:c(1)})})', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:kv';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{||@p}:p).raku, '(:b(${:c(${:c(1)})}),)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{||@p}:p';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","q","c";
    is (%t{||@p}:exists).raku, '(Bool::True, Bool::False, Bool::False)', 'my %t=b=>{c=>{c=>1}}; my @p="b","q","c"; %t{||@p}:exists';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","d";
    is ((%t{||@p} = 5)).raku, '(5, Any, Any)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","d"; (%t{||@p} = 5)';
    is (%t).raku, '{:b(5), :c(Any), :d(Any)}', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[||@p]).raku, '($[1, [2, 3]], 4, $[1, [2, 3]])', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[||@p]';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[||@p]:exists).raku, '(Bool::True, Bool::True, Bool::True)', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[||@p]:exists';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[||@p]:kv).raku, '(0, $[1, [2, 3]], 1, 4, 0, $[1, [2, 3]])', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[||@p]:kv';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|| <b c>}).raku, '(${:c(${:c(1)})}, Any)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|| <b c>}';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my @a=1,2,3; my @i=0,2;
    is (@a[||@i]:kv).raku, '(0, 1, 2, 3)', 'my @a=1,2,3; my @i=0,2; @a[||@i]:kv';
    is (@a).raku, '[1, 2, 3]', '... and the container afterwards';
}
{
    my @a=[1,2],[3,4]; my @i=1,0;
    is (@a[||@i]:!exists).raku, '(Bool::False, Bool::False)', 'my @a=[1,2],[3,4]; my @i=1,0; @a[||@i]:!exists';
    is (@a).raku, '[[1, 2], [3, 4]]', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|@p}).raku, '(${:c(${:c(1)})}, Any, Any)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|@p}';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|@p}:exists).raku, '(Bool::True, Bool::False, Bool::False)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|@p}:exists';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|@p}:delete).raku, '(${:c(${:c(1)})}, Any, Any)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|@p}:delete';
    is (%t).raku, '{}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|@p}:k).raku, '("b",)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|@p}:k';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|@p}:kv).raku, '("b", ${:c(${:c(1)})})', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|@p}:kv';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","c";
    is (%t{|@p}:p).raku, '(:b(${:c(${:c(1)})}),)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","c"; %t{|@p}:p';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","q","c";
    is (%t{|@p}:exists).raku, '(Bool::True, Bool::False, Bool::False)', 'my %t=b=>{c=>{c=>1}}; my @p="b","q","c"; %t{|@p}:exists';
    is (%t).raku, '{:b(${:c(${:c(1)})})}', '... and the container afterwards';
}
{
    my %t=b=>{c=>{c=>1}}; my @p="b","c","d";
    is ((%t{|@p} = 5)).raku, '(5, Any, Any)', 'my %t=b=>{c=>{c=>1}}; my @p="b","c","d"; (%t{|@p} = 5)';
    is (%t).raku, '{:b(5), :c(Any), :d(Any)}', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[|@p]).raku, '($[1, [2, 3]], 4, $[1, [2, 3]])', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[|@p]';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[|@p]:exists).raku, '(Bool::True, Bool::True, Bool::True)', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[|@p]:exists';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my @a=[1,[2,3]],4; my @p=0,1,0;
    is (@a[|@p]:kv).raku, '(0, $[1, [2, 3]], 1, 4, 0, $[1, [2, 3]])', 'my @a=[1,[2,3]],4; my @p=0,1,0; @a[|@p]:kv';
    is (@a).raku, '[[1, [2, 3]], 4]', '... and the container afterwards';
}
{
    my @a=1,2,3; my @i=0,2;
    is (@a[|@i]:kv).raku, '(0, 1, 2, 3)', 'my @a=1,2,3; my @i=0,2; @a[|@i]:kv';
    is (@a).raku, '[1, 2, 3]', '... and the container afterwards';
}
{
    my @a=[1,2],[3,4]; my @i=1,0;
    is (@a[|@i]:!exists).raku, '(Bool::False, Bool::False)', 'my @a=[1,2],[3,4]; my @i=1,0; @a[|@i]:!exists';
    is (@a).raku, '[[1, 2], [3, 4]]', '... and the container afterwards';
}
{
    my @a=[1,2],[3,4]; my @i=1,(0,1);
    is (@a[|@i]:kv).raku, '(1, $[3, 4])', 'my @a=[1,2],[3,4]; my @i=1,(0,1); @a[|@i]:kv';
    is (@a).raku, '[[1, 2], [3, 4]]', '... and the container afterwards';
}

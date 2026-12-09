use Test;

# IterationBuffer's own methods answer on every call route: a direct call and
# a dynamic name.

{
    my \T = IterationBuffer;
    my $b = T.new;
    my $tail = T.new; $tail.push(3); $tail.push(4);
    my $head = T.new; $head.push(-1);
    $b."push"(1);
    $b.push(2);
    $b.unshift(0);
    $b."append"($tail);
    $b.prepend($head);
    is $b."elems"(), 6, "{T.^name}: dynamic .elems";
    is $b."AT-POS"(1), 0, "{T.^name}: dynamic .AT-POS";
    $b."BIND-POS"(0, 'x');
    is $b.AT-POS(0), 'x', "{T.^name}: dynamic .BIND-POS";
    is $b."List"().join(','), 'x,0,1,2,3,4', "{T.^name}: dynamic .List";
    is $b."Seq"().elems, 6, "{T.^name}: dynamic .Seq";
    is $b."Slip"().elems, 6, "{T.^name}: dynamic .Slip";
    is $b."iterator"().pull-one, 'x', "{T.^name}: dynamic .iterator";
    $b."clear"();
    is $b.elems, 0, "{T.^name}: dynamic .clear";
}

done-testing;

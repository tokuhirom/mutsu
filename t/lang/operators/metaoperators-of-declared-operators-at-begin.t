use Test;

# A metaoperator of a declared operator finds that operator while the unit
# compiles, whatever way it is written, and its routine takes a capture.

plan 33;

sub infix:<xy>($a, $b) { "$a-$b" }
sub prefix:<neg>($a) { "n$a" }
sub postfix:<pp>($a) { "p$a" }

is (BEGIN &infix:<xy>(1, 2)), '1-2', 'the routine of the operator';
is (BEGIN &infix:<Rxy>(1, 2)), '2-1', '&infix:<Rxy>';
is (BEGIN &infix:<RRxy>(1, 2)), '1-2', '&infix:<RRxy>';
is (BEGIN &infix:<Zxy>((1, 2), (3, 4)).join(' ')), '1-3 2-4', '&infix:<Zxy>';
is (BEGIN &infix:<Xxy>((1, 2), (3, 4)).join(' ')), '1-3 1-4 2-3 2-4', '&infix:<Xxy>';
is (BEGIN &prefix:<[xy]>(1, 2, 3)), '1-2-3', '&prefix:<[xy]>';
is (BEGIN 1 Rxy 2), '2-1', 'Rxy as an infix';
is (BEGIN ((1, 2) >>xy<< (3, 4)).join(' ')), '1-3 2-4', '>>xy<<';
is (BEGIN ((1, 2) »xy» 4).join(' ')), '1-4 2-4', '»xy»';
is (BEGIN (neg« (1, 2)).join(' ')), 'n1 n2', 'neg«';
is (BEGIN ((1, 2)»pp).join(' ')), 'p1 p2', '»pp';

constant K = &infix:<Rxy>(1, 2);
is K, '2-1', 'in the value of a constant';

is &infix:<RZxy>((1, 2), (3, 4)).join(' '), '3-1 4-2', '&infix:<RZxy> at run time';
is &infix:<R[xy]>(1, 2), '2-1', '&infix:<R[xy]>';
is &infix:<Sxy>(1, 2), '1-2', '&infix:<Sxy>';

sub calls-it { &infix:<Rxy>(3, 4) }
is (BEGIN calls-it()), '4-3', 'in a routine that a BEGIN calls';

for &infix:<R+>, 'R+', &infix:<Z+>, 'Z+', &infix:<X+>, 'X+', &prefix:<[+]>, '[+]',
    &prefix:<[\+]>, '[\+]', &infix:<Rxy>, 'Rxy', &infix:<!eq>, '!eq', &infix:<»+«>, '»+«'
    -> &op, $name {
    is &op.arity, 0, "$name has no required argument";
    is &op.count, Inf, "$name takes any number of arguments";
}
is &prefix:<-«>.arity, 1, 'a hyper prefix takes one';

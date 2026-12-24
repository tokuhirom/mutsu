use Test;

# `$OUTER::_` is the topic of the block around the one it is written in,
# whatever the inner block's own topic is.

plan 40;

$_ = 8;
{
    my @got;
    for 3 { @got.push: $OUTER::OUTER::_ }
    for 3 { for 4 { @got.push: $OUTER::_ } }
    for 3 { for 4 { @got.push: $OUTER::OUTER::_ } }
    is-deeply @got, [8, 3, 8], 'in a for loop';
}

sub answers($code, $expected, $what = $code) {
    is-deeply EVAL('$_ = 8; ' ~ $code), $expected, $what;
}
answers 'do for 3 { $OUTER::_ }', (8,);
answers 'do for 3 { OUTER::<$_> }', (8,);
answers 'do for 3 { OUTER::("\$_") }', (8,);
answers 'do for 3 { $::("OUTER::_") }', (8,);
answers 'do for 3 { $OUTERS::_ }', (8,);
answers '($OUTER::_ for 3, 4)', (8, 8);
answers 'my @r; for 3 { @r.push: $_ for $OUTER::_ }; @r', [8];
answers 'my @r; for 3 { @r.push($OUTER::_) for 5, 6 }; @r', [3, 3], 'a loop modifier has a topic';
answers 'do given 3 { $OUTER::_ }', 8;
answers 'do with 3 { $OUTER::_ }', 8;
answers 'do without Any { $OUTER::_ }', 8;
answers 'do with Any { } else { $OUTER::_ }', 8;
answers 'do with Any { } orwith 4 { $OUTER::_ }', 8;
answers 'do if 3 -> $_ { $OUTER::_ }', 8;
answers 'do if 0 { } elsif 1 { $OUTER::_ }', 8;
answers 'do for 3 { if 1 { $OUTER::_ } }', (3,);
answers 'do for 3 { if 1 { $OUTER::OUTER::_ } }', (8,);
answers 'do for 3 { with 4 { $OUTER::OUTER::_ } }', (8,);
answers 'do for 3 -> $_ { $OUTER::_ }', (8,);
answers 'do for 3 -> $x { $OUTER::_ }', (8,);
answers '(1, 2).map({ $_ + $OUTER::_ }).List', (9, 10);
answers '(1, 9).grep(* < $OUTER::_).List', (1,);
answers 'sub f { $_ = 1; $OUTER::_ }; f', 8;
answers 'my $r = f(4); sub f($_) { $OUTER::_ + $_ }; $r', 12, 'a sub called ahead of its declaration';
answers 'class A { method m { $_ = 2; [$OUTER::_, do { $OUTER::_ }] } }; A.m', [8, 2];
answers 'my &b = { $OUTER::_ }; $_ = 9; b(2)', 9, 'the topic when the block runs';
answers 'do for 3 { "$OUTER::_ {$OUTER::OUTER::_}" }', ('8 8',);
answers 'my $r; try { die 1; CATCH { $r = $OUTER::_; default { } } }; $r', 8;
answers 'do for 3 { do when 3 { $OUTER::OUTER::_ } }', (8,);

answers 'for 3 { $OUTER::_ = 5 }; $_', 5;
answers 'for 3 { OUTER::<$_> = 5 }; $_', 5;
answers 'for 1..2 { $OUTER::_ += $_ }; $_', 11;
answers 'for 3 { $OUTER::_++ }; $_', 9;
for 3 { $OUTER::_ .= succ }
is $_, 9, 'a method assignment';
answers 'my @a = 1, 2; for @a { for 1 { $OUTER::_++ } }; @a', [2, 3], 'an element';
answers 'my @r; for 3 { @r.push: $OUTER::_; $OUTER::_ = 9; @r.push: $OUTER::_ }; @r', [8, 9];

answers '{ $OUTER::_ }()', 8;
answers 'do for 3 { { $OUTER::_ }() }', (3,);
answers 'my @r; for <a b> { for 1..2 { @r.push: $OUTER::_ ~ $_ } }; @r', ['a1', 'a2', 'b1', 'b2'];

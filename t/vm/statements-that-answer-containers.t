use Test;

# A statement in parentheses, a `do` or `try` block and `quietly` answer the
# container their last value lives in, wherever that container is used.

my $y = 0;
sub rw($q is rw) { $q = 9 }
sub raw(\q) { q = 9 }

subtest '(do $x)' => {
    plan 10;
    { my $x = 5; rw((do $x)); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw((do $x)); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = (do $x); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given (do $x) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with (do $x) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for (do $x) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; (do $x) += 3; is $x, 8, '`+=`' }
    { my $x = 5; (do $x) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = ((do $x), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = (do $x); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '(try $x)' => {
    plan 10;
    { my $x = 5; rw((try $x)); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw((try $x)); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = (try $x); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given (try $x) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with (try $x) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for (try $x) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; (try $x) += 3; is $x, 8, '`+=`' }
    { my $x = 5; (try $x) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = ((try $x), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = (try $x); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '($x if 1)' => {
    plan 10;
    { my $x = 5; rw(($x if 1)); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw(($x if 1)); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = ($x if 1); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given ($x if 1) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with ($x if 1) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for ($x if 1) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; ($x if 1) += 3; is $x, 8, '`+=`' }
    { my $x = 5; ($x if 1) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = (($x if 1), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = ($x if 1); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '($x unless 0)' => {
    plan 10;
    { my $x = 5; rw(($x unless 0)); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw(($x unless 0)); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = ($x unless 0); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given ($x unless 0) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with ($x unless 0) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for ($x unless 0) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; ($x unless 0) += 3; is $x, 8, '`+=`' }
    { my $x = 5; ($x unless 0) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = (($x unless 0), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = ($x unless 0); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '($x with 1)' => {
    plan 10;
    { my $x = 5; rw(($x with 1)); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw(($x with 1)); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = ($x with 1); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given ($x with 1) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with ($x with 1) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for ($x with 1) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; ($x with 1) += 3; is $x, 8, '`+=`' }
    { my $x = 5; ($x with 1) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = (($x with 1), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = ($x with 1); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '($x given 1)' => {
    plan 10;
    { my $x = 5; rw(($x given 1)); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw(($x given 1)); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = ($x given 1); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given ($x given 1) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with ($x given 1) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for ($x given 1) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; ($x given 1) += 3; is $x, 8, '`+=`' }
    { my $x = 5; ($x given 1) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = (($x given 1), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = ($x given 1); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '(quietly $x)' => {
    plan 10;
    { my $x = 5; rw((quietly $x)); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw((quietly $x)); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = (quietly $x); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given (quietly $x) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with (quietly $x) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for (quietly $x) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; (quietly $x) += 3; is $x, 8, '`+=`' }
    { my $x = 5; (quietly $x) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = ((quietly $x), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = (quietly $x); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '(if 1 { $x })' => {
    plan 10;
    { my $x = 5; rw((if 1 { $x })); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw((if 1 { $x })); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = (if 1 { $x }); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given (if 1 { $x }) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with (if 1 { $x }) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for (if 1 { $x }) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; (if 1 { $x }) += 3; is $x, 8, '`+=`' }
    { my $x = 5; (if 1 { $x }) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = ((if 1 { $x }), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = (if 1 { $x }); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '(do given 1 { $x })' => {
    plan 10;
    { my $x = 5; rw((do given 1 { $x })); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw((do given 1 { $x })); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = (do given 1 { $x }); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given (do given 1 { $x }) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with (do given 1 { $x }) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for (do given 1 { $x }) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; (do given 1 { $x }) += 3; is $x, 8, '`+=`' }
    { my $x = 5; (do given 1 { $x }) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = ((do given 1 { $x }), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = (do given 1 { $x }); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '(do { 1 ?? $x !! $y })' => {
    plan 10;
    { my $x = 5; rw((do { 1 ?? $x !! $y })); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw((do { 1 ?? $x !! $y })); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = (do { 1 ?? $x !! $y }); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given (do { 1 ?? $x !! $y }) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with (do { 1 ?? $x !! $y }) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for (do { 1 ?? $x !! $y }) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; (do { 1 ?? $x !! $y }) += 3; is $x, 8, '`+=`' }
    { my $x = 5; (do { 1 ?? $x !! $y }) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = ((do { 1 ?? $x !! $y }), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = (do { 1 ?? $x !! $y }); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest '(do { do { $x } })' => {
    plan 10;
    { my $x = 5; rw((do { do { $x } })); is $x, 9, 'an `is rw` parameter' }
    { my $x = 5; raw((do { do { $x } })); is $x, 9, 'a raw parameter' }
    { my $x = 5; my \z = (do { do { $x } }); z = 9; is $x, 9, 'a sigilless declaration' }
    { my $x = 5; given (do { do { $x } }) { $_ = 9 }; is $x, 9, 'the topic of `given`' }
    { my $x = 5; with (do { do { $x } }) { $_ = 9 }; is $x, 9, 'the topic of `with`' }
    { my $x = 5; for (do { do { $x } }) { $_ = 9 }; is $x, 9, 'the topic of `for`' }
    { my $x = 5; (do { do { $x } }) += 3; is $x, 8, '`+=`' }
    { my $x = 5; (do { do { $x } }) .= succ; is $x, 6, '`.=`' }
    { my $x = 5; my $l = ((do { do { $x } }), 1); $l[0] = 9; is $x, 9, 'a list item' }
    { my $x = 5; my $v = (do { do { $x } }); $v = 9; is $x, 5, 'a copy by assignment' }
}

subtest 'conditionals and elements' => {
    plan 5;
    { my $x = 5; my $z = 6; (1 ?? $x !! $z) .= succ; is "$x $z", '6 6', '`.=` stores through the chosen arm' }
    { my $x = 5; my $z = 6; (0 ?? $x !! $z) .= succ; is "$x $z", '5 7', '... the other one too' }
    { my @a = 1, 2; (do @a[0]) += 3; is @a, [4, 2], '`+=` on an element' }
    { my %h = a => 1; my \z = (%h<a> if 1); z = 9; is %h<a>, 9, 'an element bound by a sigilless name' }
    { my %h; my $v = (do %h<k>); is %h.elems, 0, 'reading a missing element creates nothing' }
}

done-testing;

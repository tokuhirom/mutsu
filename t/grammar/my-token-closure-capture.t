use Test;

# A `my token` / `my rule` declared in a block is that block's `&name`
# binding: a closure created in the block keeps matching against it after
# the block has exited, as a block's `sub` does (#21762).

plan 7;

my &c;
{ sub ss { }; my token t { ^ "  " }; &c = -> $l { so $l ~~ &t } }
ok c("  x"), 'a closure keeps a block token next to a sub';
nok c("x"), 'and the token still rejects what it should';

my &d;
{ my token t2 { ^ "  " }; &d = -> $l { so $l ~~ &t2 } }
ok d("  x"), 'a block token alone';

my &e = sub { sub ss2 { }; my token t3 { ^ "  " }; -> $l { so $l ~~ &t3 } }();
ok e("  x"), 'a routine token (already worked)';

my @r;
for 1, 2 -> $n { my token tn { ^ $n }; @r.push: -> $l { so $l ~~ &tn } }
is-deeply (@r[0]("1x"), @r[1]("1x"), @r[1]("2x")), (True, False, True),
    'each loop iteration keeps its own token';

my $s = supply {
    my token ind { ^ "  " };
    whenever Supply.from-list("  a", "b") -> $l { emit so $l ~~ &ind }
};
is-deeply $s.list, (True, False), 'a whenever body in a supply block';

{ my rule rr { foo }; &c = -> $l { so $l ~~ &rr } }
ok c("foo"), 'a block rule';

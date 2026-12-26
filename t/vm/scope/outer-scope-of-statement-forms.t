use Test;

# `OUTER::` counts the scopes Raku makes: a statement modifier is none, a thunk
# (`xx`, a parameter default, a phaser over a bare statement) is one.

my $x = 3;

# --- statement modifiers
{
    my $x = 3;
    my sub ret-if { my $x = 4; return $OUTER::x if 1 }
    is ret-if, 3, 'return ... if';
    my sub ret-unless { my $x = 4; return $OUTER::x unless 0 }
    is ret-unless, 3, 'return ... unless';
    my sub ret-list { my $x = 4; return ($OUTER::x, 1) if 1 }
    is-deeply ret-list, (3, 1), 'a returned list';
    my sub ret-rest { my $x = 4; return $OUTER::x if 1; 5 }
    is ret-rest, 3, 'return ... if with statements after it';
    my sub in-if { my $x = 4; if 1 { return $OUTER::x if 1 } }
    is in-if, 4, 'return ... if in an if block';
    is-deeply (gather { my $x = 4; take $OUTER::x if 1 }), (3,).Seq, 'take ... if';
    my $y = 0;
    {
        my $x = 4;
        my $z = 1;
        ($y = $OUTER::x; $y++) if $z;
    }
    is $y, 4, 'a parenthesized list of statements';
}

# --- xx
{
    my $x = 4;
    is-deeply ($OUTER::x xx 2).List, (4, 4), 'the left side of xx';
    is-deeply ($OUTER::OUTER::x xx 2).List, (3, 3), 'two scopes out of it';
    my $n = 2;
    is-deeply (($OUTER::x + 1) xx $n).List, (5, 5), 'a repetition known at run time';
}

# --- signatures
{
    my $x = 4;
    my sub default($y = $OUTER::x) { $y }
    nok default.defined, 'the signature is the scope around a parameter default';
    my sub two($y = $OUTER::OUTER::x) { $y }
    is two, 4, 'two scopes out of a default';
    my sub own($x = 7, $y = $OUTER::x) { $y }
    is own, 7, 'the parameters are the scope around a default';
    my &pointy = -> $y = $OUTER::OUTER::x { $y };
    is pointy(), 4, 'a pointy block';
}

# --- phasers over a bare statement
{
    my $x = 3;
    my @seen;
    {
        my $x = 4;
        LEAVE @seen.push: $OUTER::x;
        LEAVE @seen.push: $OUTER::OUTER::x;
    }
    is-deeply @seen, [3, 4], 'LEAVE of a block';
    @seen = ();
    my sub leaves { my $x = 4; LEAVE @seen.push: $OUTER::x; 5 }
    leaves;
    is-deeply @seen, [4], 'LEAVE of a sub';
    @seen = ();
    for 1, 2 {
        my $x = 4;
        NEXT @seen.push: $OUTER::x;
        LAST @seen.push: $OUTER::OUTER::x;
    }
    is-deeply @seen, [4, 4, 3], 'NEXT and LAST of a loop';
    @seen = ();
    {
        my $x = 4;
        LEAVE { @seen.push: $OUTER::x }
    }
    is-deeply @seen, [4], 'LEAVE over a block';
    my sub post { my $x = 4; POST $OUTER::x == 4; 5 }
    is post, 5, 'POST';
}

# A declaration under a phaser still belongs to the block.
{
    ENTER my $declared = 5;
    is $declared, 5, 'ENTER my $x';
}

done-testing;

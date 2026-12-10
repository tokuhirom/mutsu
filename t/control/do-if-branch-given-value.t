use Test;

plan 6;

# A `do if` whose branch holds a non-final `given` still yields the value of
# the branch that ran (DSL::Shared's ToWorkflowCode, #20754).
{
    my @c = <a b c>;
    my $degree = 1;
    my @r = do if @c.elems > 1 && $degree > 1 {
        given 1 { when 2 { } }
        @c.map({ $_ ~ 1 });
    } else {
        @c.map({ $_ ~ 2 });
    }
    is-deeply @r, ['a2', 'b2', 'c2'], 'else branch value, given in the then branch';
}

{
    my $r = do if True { given 1 { }; 5 };
    is $r, 5, 'taken branch with a non-final given';
}

{
    my @seen;
    my $r = do if True { given 2 { when 2 { @seen.push: 'when' } }; 6 };
    is $r, 6, 'a when inside the non-final given does not end the branch';
    is-deeply @seen, ['when'], 'the when block ran';
}

{
    my $r = do if False { 1 } elsif True { given 3 { }; 7 } else { 8 };
    is $r, 7, 'elsif branch with a non-final given';
}

{
    my $r = do if True { given 4 { $_ * 2 } };
    is $r, 8, 'a final given is still the branch value';
}

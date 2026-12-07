use Test;

plan 5;

{
    my $seen;
    my $m = 'install';
    CATCH { when X::AdHoc { $seen = EVAL q[$m]; .resume } }
    { my $m = 'throw'; die 'x' }
    is "$seen/$m", 'install/install', 'CATCH EVAL reads the installing lexical';
}

{
    my $seen;
    my $m = 'install';
    CATCH { when X::AdHoc { EVAL q[$m = 'changed']; .resume } }
    { my $m = 'throw'; die 'x'; $seen = $m }
    is "$m/$seen", 'changed/throw', 'CATCH EVAL writes the installing lexical, not the throw-site shadow';
}

{
    sub throw-with-shadow() { my $m = 'callee'; die 'x'; $m }
    my $m = 'install';
    CATCH { when X::AdHoc { EVAL q[$m = 'changed']; .resume } }
    my $seen = throw-with-shadow();
    is "$m/$seen", 'changed/callee', 'a deeper throw-site shadow stays distinct';
}

{
    my $m = 'install';
    CATCH { when X::AdHoc { $m = 'changed'; .resume } }
    { my $m = 'throw'; die 'x' }
    is $m, 'changed', 'direct CATCH slot write survives a shadowing block exit';
}

{
    my $n = 0;
    CATCH { when X::AdHoc { EVAL q[$n++]; .resume } }
    die 'one';
    die 'two';
    is $n, 2, 'repeated CATCH EVAL writes accumulate';
}

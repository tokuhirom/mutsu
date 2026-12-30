use Test;

plan 5;

# A module whose mainline calls `fail` has no routine to leave: `require`
# throws the exception.

my $dir = $*TMPDIR.add("mutsu-require-fail-{$*PID}-{(^1_000_000).pick}");
mkdir $dir;
sub remove($d) { .d ?? remove($_) !! .unlink for $d.dir; $d.rmdir }
LEAVE remove($dir);
$dir.add("FailsAtOnce$_.rakumod").spurt('fail "docs only";') for 1 .. 4;

EVAL "use lib '$dir'; dies-ok \{ require FailsAtOnce1 }, 'dies-ok sees it';";
EVAL "use lib '$dir'; try \{ require FailsAtOnce2 }; ok \$!.defined, 'so does try';";
EVAL qq:to/END/;
    use lib '$dir';
    \{
        require FailsAtOnce3;
        CATCH \{ default \{ like .message, /'docs only'/, 'and a CATCH beside it' } }
    }
    END
EVAL qq:to/END/;
    use lib '$dir';
    sub runs(&code) \{
        code();
        CATCH \{ default \{ return 'died' } }
        'lived'
    }
    is runs(\{ require FailsAtOnce4; 5 }), 'died', 'and a CATCH of the routine that runs the block';
    END
pass 'the program goes on';

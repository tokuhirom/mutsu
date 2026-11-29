use Test;

# Whether an instance gets a DESTROY is decided when it is built: a DESTROY
# added later runs for the instances built after it, not for those already
# alive (rakudo's behaviour). Every way a DESTROY can arrive later must reach
# the instances built after it: `.^add_method`, a class declared by `EVAL`, a
# subclass declared later, and instances built on other threads.
#
# mutsu runs a DESTROY at refcount death; rakudo runs finalizers lazily at a
# later collection, so its counts here depend on GC timing.

plan 6;

sub churn() {
    for ^4 { my @junk = (^5000).map({ [$_] }); $*VM.request-garbage-collection }
}

# In a child process: a DESTROY declared anywhere else in this file would
# already exist when these instances are built.
{
    my $child = q:to/RAKU/;
        sub churn() {
            for ^4 { my @junk = (^5000).map({ [$_] }); $*VM.request-garbage-collection }
        }
        my $count = 0;
        class Base { has $.n }
        my @pre = (^50).map({ Base.new(n => $_) });
        Base.^add_method('DESTROY', method { $count++ });
        Base.^compose;
        my @post = (^50).map({ Base.new(n => $_) });
        @pre = ();
        churn();
        say $count;
        @post = ();
        churn();
        say $count;
        RAKU
    my @out = run($*EXECUTABLE, '-e', $child, :out).out.slurp(:close).lines;
    is @out[0], '0', 'instances built before an .^add_method DESTROY do not run it';
    is @out[1], '50', 'instances built after it do';
}

{
    my $count = 0;
    my $cls = EVAL 'my class Late { has $.n; submethod DESTROY { $count++ } }; Late';
    my @objs = (^30).map({ $cls.new(n => $_) });
    @objs = ();
    churn();
    is $count, 30, 'a class declared by EVAL runs its DESTROY';
}

{
    my $count = 0;
    class Parent { has $.n }
    my @parents = (^20).map({ Parent.new(n => $_) });
    my $child = EVAL 'my class Child is Parent { submethod DESTROY { $count++ } }; Child';
    my @kids = (^20).map({ $child.new(n => $_) });
    @parents = (); @kids = ();
    churn();
    is $count, 20, 'a subclass declared later runs DESTROY for its own instances only';
}

{
    my $count = 0;
    class Threaded { has $.n; submethod DESTROY { $count++ } }
    my @t = (^4).map: -> $w {
        start { (^25).map({ Threaded.new(n => $w * 100 + $_) }).Array }
    };
    my @objs = (await @t).map(*.Slip);
    is @objs.elems, 100, 'instances built on four threads';
    @objs = (); @t = ();
    churn();
    is $count, 100, 'all run their DESTROY';
}

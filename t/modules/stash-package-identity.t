use Test;

# A package has one Stash even when its members change (#23516).
plan 10;

package Shelf {
    our $book = 1;
    our sub read { 'read' }
    our @pages = 1, 2;
    my $hidden = 0;
    class Cover { }
}
package Other { }

ok Shelf.WHO =:= Shelf::, 'WHO and trailing colons address the same object';
ok Shelf:: =:= Shelf::, 'two stash reads share identity';
is Shelf.WHO.WHICH, Shelf::.WHICH, 'WHO and the stash have the same WHICH';
nok Shelf.WHO =:= Other.WHO, 'different packages have different stashes';
nok Stash.new === Stash.new, 'separately constructed stashes are distinct';
nok Shelf.WHO.clone === Shelf.WHO, 'a clone has its own identity';
is Shelf::.keys.sort.join('|'), '$book|&read|@pages|Cover', 'only public symbols are listed';
my $before = Shelf.WHO;
Shelf::<$later> = 23;
ok $before === Shelf::, 'adding a symbol keeps the identity';
is Shelf.WHO{'$later'}, 23, 'a fresh read sees the new symbol';
is (await start { Shelf.WHO.WHICH }), $before.WHICH, 'a worker sees the same identity';

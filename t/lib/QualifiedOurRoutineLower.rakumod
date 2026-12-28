# A package with a lowercase name, declared in a block.
package qor {
    our $seen = '';

    our sub run(|c) { $seen = c.list.elems ~ '/' ~ c.hash.keys.sort.join(','); 'r' }
}

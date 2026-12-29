# Element stores through a scalar are as fast as through `@a` and `%h`

`$x[1] = $v`, `$x[1]++`, `$h<k> += 1` and `$o.a[1] += 1`, where a scalar or an
accessor holds the array or the hash, took from several to a hundred times the work of the
same store on a variable declared with `@` or `%`. They now write into the
container directly.

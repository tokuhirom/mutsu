# `await` waits for a supply block as long as it takes

`await $supply` and `$supply.Promise` gave up on a `supply` block after 30
seconds and answered with `Nil`, without an error. They now wait until the block
is done. So does `.Array` of a supply that is still emitting (#25919).

# Unknown `will` traits of attributes are compile errors, and `also is cached` needs its pragma

`has $.x will nosuch { }` is refused before anything runs, with its place and
what is expected. A user's `trait_mod:<will>` gets an empty `{ }` as a block,
where it got a hash. `also is cached` without `use experimental :cached` is
refused like `is cached` in the header, and `class C is rec { also is rec }`
applies the user's trait twice instead of failing on a repeated parent (#23411).

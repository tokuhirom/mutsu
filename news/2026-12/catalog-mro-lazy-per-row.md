# The built-in type catalogue interns a type's MRO only when asked

The catalogue of built-in types keeps each row's MRO interned, as symbols
and as type ids, so dispatch does not re-intern ancestor chains on every
call. The index that holds those chains also answers whether a name is a
catalogue type at all, and building it interned every row's chain, about 460k
instructions. Under `use Test`, the first question is only "is this a
built-in type" (#19821). Each row now interns its chain on its own first
query.

`load_module` and `need` also stopped copying every class name, about 1,000
built-in catalogue rows included, into a SipHash set around each load. They
diff against a copy of the class table instead, as `use` does since #19834.

On a non-incremental release build, `mutsu -e 'use Test'` drops from 31.7M
to 30.4M instructions (-4.2%).

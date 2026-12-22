# `.?`, `.+` and `.*` see a role composed onto an array or hash

After `@c does Tagged`, `@c.tag` called the role's method, but `@c.?tag`
answered `Nil` and `@c.+tag` died with "No such method". The three modified
forms now call the array, hash or routine as its current composition, as a plain
call does (#23086).

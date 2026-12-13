# A `;` separates the elements of a grouped declaration

`my ($a, $b; $c) = 1, 2, 3` died with "Two terms in a row". rakudo reads a `;` (or `;;`) between the elements of a grouped declaration as it does in a signature, so the statement declares three variables. mutsu's grouped-declaration parser now accepts it as a separator too. Date::Calendars' `t/99-megatest.rakutest`, whose 60-element declaration has one `;`, parses again (#21661).

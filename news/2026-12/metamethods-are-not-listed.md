# A class no longer lists its metamethods among its methods

`method ^foo` in a class belongs to the class's HOW: `A.^foo` calls it. mutsu
also showed it in `.^methods` and `.^method_table`, found it with
`.^can("^foo")` and `.^lookup("^foo")`, and suggested it for a misspelled
method. As in rakudo, it is now left out of all of these.

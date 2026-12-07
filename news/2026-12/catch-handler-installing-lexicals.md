# CATCH handlers resolve their installing lexicals

An `EVAL` inside a `CATCH` handler now reads and writes the lexical that was
visible where the handler was installed. An exception raised inside a block
or routine with a same-named variable leaves that variable separate. Direct
handler assignments also survive a shadowing block's exit. #12529.

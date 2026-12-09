# Exception's `.Str`/`.gist` need no VM intercept

Both method opcodes carried their own copy of "an exception whose class
declares `method message` renders that message", ahead of every row. The
interpreter's exception entry already answers that way on every route, so the
copy is gone (ADR-11276 §9.254). Behaviour is unchanged.

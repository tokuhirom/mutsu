# X::Undeclared::Symbols.message ends with a newline

rakudo builds `X::Undeclared::Symbols`'s message as one line per report, each ending in a newline. Its `.message` therefore ends with one, and so does its gist (the `===SORRY!===` heading followed by the message). mutsu's message stopped one newline short (#20013):

```raku
try EVAL q[foo()]; say $!.message.raku;
# "Undeclared routine:\n    foo used at line 1\n"
```

About twenty sites build the text. The newline is added where the exception object is made, at the three places that construct one: `RuntimeError::typed`, `typed_msg`, and the `X::Type: text` message convention (`value::error_construct::exception_message_text`).

The error's own text is unchanged. That is what the uncaught report prints, and it was already followed by the blank line rakudo shows.

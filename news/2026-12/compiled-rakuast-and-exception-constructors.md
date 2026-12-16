Compiled calls can build core RakuAST nodes through the existing node
constructor. Array and List subclasses can use the shared constructor for
positional elements. String operators read an exception's custom message
through its inherited Str method when they need the text.

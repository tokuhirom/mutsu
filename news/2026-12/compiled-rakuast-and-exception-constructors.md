Compiled calls can build core RakuAST nodes through the existing node
constructor. Native exception construction also retains custom messages
when the receiver is a variable holding the type object. Array and List
subclasses can use the shared constructor directly for positional elements.

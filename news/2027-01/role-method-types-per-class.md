# Calling one role's method on several classes in turn is faster

A method of a role remembered the types of its signature for the class it ran
for last. A program that alternates between two classes composing the role had
them looked up again on every call. They are now kept for each class.

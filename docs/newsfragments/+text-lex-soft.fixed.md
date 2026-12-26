A token the 1.4.0 lexer rejects writes 0 bytes on every field.
+(1) and -(1) with a later token keep the message.
A closed call or member writes 0 bytes.
(true, false) on an enum keeps the message.
A hex blob in a list of lists leaves the inner pointer null.

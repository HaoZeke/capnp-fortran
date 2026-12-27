Text decode rejects a token once 64 parentheses or brackets are already open.
That matches the Cap'n Proto 1.6.1 lexer.
64 empty parentheses still decode, and 65 are a parse error.

Text decode rejects a token once 64 parentheses or brackets are already open.
That matches the Cap'n Proto 1.6.1 lexer.
64 empty parentheses still decode, and 65 are a parse error.
capnp_text_span accepts 64 empty parentheses and returns CAPNP_ERR_ARG for a 65th open parenthesis or bracket.

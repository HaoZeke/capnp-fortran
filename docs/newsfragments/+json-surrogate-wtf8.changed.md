A JSON `\u` escape is stored as one WTF-8 sequence per UTF-16 code unit,
matching capnp 1.4.0. A high surrogate followed by a low surrogate is no
longer folded into a single UTF-8 scalar.

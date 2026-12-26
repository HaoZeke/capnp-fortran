A call after a number writes 0 bytes on every field, including a bool or a list element.
A spaced hex blob still prints the message, and so does a JSON object on hex or base64 data.
(1, 2) leaves a struct empty, ((u8 = 1), i8 = 2) keeps i8, and - 1 sets a group.
